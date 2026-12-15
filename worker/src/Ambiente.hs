{-# LANGUAGE OverloadedStrings #-}

-- | Estado compartilhado entre as partes do worker.
module Ambiente
  ( Ambiente (..)
  , novoAmbiente
  , ambWorkerId
  , comTravaDeEstado
  , atualizarSituacaoSessao
  , pausarPorProblemaDeAmbiente
  , estadoParaInformar
  , enviarSePossivel
  , enviarLogsSePossivel
  ) where

import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Concurrent.STM (TVar, newTVarIO, readTVarIO)
import qualified Data.Aeson as Aeson
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time
  ( NominalDiffTime, UTCTime, addUTCTime, defaultTimeLocale, formatTime, getCurrentTime
  , getTimeZone, utcToLocalTime )
import qualified Network.WebSockets as WS

import ConfigWorker (ConfigPA (..), ConfigWorker (..), Funcao (..), Resolucao (..))
import qualified Data.ByteString.Lazy as BL
import Domain.Protocol (MsgDoWorker, codificarLogsDemanda)
import Domain.Types (DemandaId, EstadoWorker (..), WorkerId)
import Log (registrar)
import SessaoGrafica
import Util (tentar)

data Ambiente = Ambiente
  { ambConfig :: ConfigWorker
  , ambDirPendentes :: FilePath
    -- ^ Pasta dos resultados ainda não confirmados pelo orquestrador.
  , ambDirLogs :: FilePath
    -- ^ Pasta dos logs de execução (saída do programa de cada demanda).
  , ambEstado :: TVar EstadoWorker
    -- ^ Livre ou Ocupada (o que o worker está fazendo). A disponibilidade da
    -- sessão gráfica é verificada à parte, ver 'estadoParaInformar'.
  , ambConexao :: TVar (Maybe WS.Connection)
    -- ^ Conexão atual com o orquestrador; Nothing enquanto desconectado.
  , ambTravaEstado :: MVar ()
    -- ^ Ver 'comTravaDeEstado'.
  , ambUltimaSessao :: IORef (Maybe SituacaoSessao)
    -- ^ Última situação da sessão gráfica, para registrar só as mudanças.
  , ambPausa :: IORef (Maybe (UTCTime, Text))
    -- ^ Ver 'pausarPorProblemaDeAmbiente'.
  }

-- | Ambiente inicial: worker Livre e sem conexão.
novoAmbiente :: ConfigWorker -> FilePath -> FilePath -> IO Ambiente
novoAmbiente cfg dirPendentes dirLogs =
  Ambiente cfg dirPendentes dirLogs <$> newTVarIO Livre <*> newTVarIO Nothing <*> newMVar ()
    <*> newIORef Nothing <*> newIORef Nothing

-- | Por quanto tempo o worker fica indisponível depois de o script informar um
-- problema de ambiente.
duracaoPausa :: NominalDiffTime
duracaoPausa = 5 * 60

-- | Deixa o worker indisponível por 'duracaoPausa', com o motivo informado pelo
-- script. Sem isso, um problema que o próprio worker não detecta (ex.: uma
-- verificação que só o script faz) faria a demanda ser despachada e recusada
-- de novo a cada heartbeat.
pausarPorProblemaDeAmbiente :: Ambiente -> Text -> IO ()
pausarPorProblemaDeAmbiente amb motivo = do
  agora <- getCurrentTime
  writeIORef (ambPausa amb) (Just (addUTCTime duracaoPausa agora, motivo))

ambWorkerId :: Ambiente -> WorkerId
ambWorkerId = cfgWorkerId . ambConfig

-- | Executa uma ação com exclusão mútua sobre o estado informado ao orquestrador.
--
-- O heartbeat decide o estado e o envia dentro da trava; o recebimento de uma
-- demanda decide se a aceita e marca Ocupada dentro da trava. Assim um
-- heartbeat com um estado lido antes da demanda (Livre ou Indisponivel) nunca
-- é enviado depois da resposta a ela, o que faria o orquestrador liberar um
-- worker que está executando.
comTravaDeEstado :: Ambiente -> IO a -> IO a
comTravaDeEstado amb acao = withMVar (ambTravaEstado amb) (const acao)

-- | Verifica a sessão gráfica (só nos workers de PA) e registra no log quando a
-- situação muda.
atualizarSituacaoSessao :: Ambiente -> IO SituacaoSessao
atualizarSituacaoSessao amb = do
  agora <- getCurrentTime
  pausa <- readIORef (ambPausa amb)
  atual <- case pausa of
    Just (ate, motivo) | agora < ate -> do
      fuso <- getTimeZone ate
      pure $ SessaoInutilizavel $
        motivo <> "; nova tentativa a partir das "
          <> T.pack (formatTime defaultTimeLocale "%H:%M:%S" (utcToLocalTime fuso ate))
    _ -> case cfgFuncao (ambConfig amb) of
      -- O IPED roda sem interface gráfica
      ProcessaIPED _ -> pure SessaoUtilizavel
      ProcessaPA configPA -> verificarSessaoGrafica RequisitosTela
        { reqResolucao = (\r -> (largura r, altura r)) <$> paResolucao configPA
        , reqEscala = paEscala configPA
        }
  anterior <- atomicModifyIORef' (ambUltimaSessao amb) (\a -> (Just atual, a))
  if anterior == Just atual
    then pure ()
    else registrar "Sessão gráfica" $ case atual of
      SessaoUtilizavel -> "Utilizável para automação."
      SessaoInutilizavel motivo -> "Inutilizável (o worker não aceitará demandas): " <> motivo <> "."
  pure atual

-- | Estado a informar ao orquestrador. Durante uma execução, é sempre Ocupada.
-- Fora dela, depende da sessão gráfica: Livre se ela permite automação,
-- Indisponivel com o motivo se não.
estadoParaInformar :: Ambiente -> IO EstadoWorker
estadoParaInformar amb = do
  estado <- readTVarIO (ambEstado amb)
  case estado of
    Ocupada _ -> pure estado
    _ -> do
      situacao <- atualizarSituacaoSessao amb
      pure $ case situacao of
        SessaoUtilizavel -> Livre
        SessaoInutilizavel motivo -> Indisponivel motivo

-- | Envia uma mensagem pela conexão atual, se houver. Como a conexão pode ser
-- trocada por uma reconexão durante a execução de uma demanda, quem executa
-- trabalho longo deve usar esta função em vez de guardar um 'WS.Connection'.
-- Falhas são registradas e não propagadas.
enviarSePossivel :: Ambiente -> MsgDoWorker -> IO ()
enviarSePossivel amb msg = do
  mConn <- readTVarIO (ambConexao amb)
  case mConn of
    Nothing -> registrar "Conexão" "Sem conexão com o orquestrador; mensagem não enviada."
    Just conn -> do
      r <- tentar (WS.sendTextData conn (Aeson.encode msg))
      case r of
        Left e -> registrar "Conexão" $ "Falha ao enviar mensagem: " <> T.pack (show e)
        Right () -> pure ()

-- | Envia o pacote de logs de uma demanda (ver 'codificarLogsDemanda'). Como em
-- 'enviarSePossivel', falhas são registradas e não propagadas: o pacote fica na
-- pasta de pendentes e é reenviado na próxima conexão.
enviarLogsSePossivel :: Ambiente -> DemandaId -> FilePath -> IO ()
enviarLogsSePossivel amb did arquivo = do
  mConn <- readTVarIO (ambConexao amb)
  case mConn of
    Nothing -> registrar "Conexão" "Sem conexão com o orquestrador; logs não enviados (ficam para a próxima conexão)."
    Just conn -> do
      r <- tentar (BL.readFile arquivo >>= WS.sendBinaryData conn . codificarLogsDemanda did)
      case r of
        Left e -> registrar "Conexão" $ "Falha ao enviar logs: " <> T.pack (show e)
        Right () -> pure ()
