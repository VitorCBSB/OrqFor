{-# LANGUAGE OverloadedStrings #-}

-- | Execução de uma demanda: processamento pelo Physical Analyzer (script
-- AutoHotkey), processamento pelo IPED do UFDR gerado, compactação dos
-- resultados e envio do resultado ao orquestrador. Cada etapa fica num módulo
-- de "Etapas"; aqui ficam a sequência delas e o que acontece ao fim.
--
-- Cada demanda ganha uma pasta dentro de "pastaDemandas":
--
-- > demanda-<id>_<data de criação>\
-- >     2_Processados_Cellebrite\    saída do Physical Analyzer, com o .ufdr
-- >     3_Processados_IPED\          saída do IPED, com a lista de arquivos
-- >                                  (FileList.csv ou Lista de Arquivos.csv) e o .sha256 dela
-- >     Dados_Processados.7z         as duas pastas acima, compactadas com senha
-- >     Dados_Processados.7z.sha256  o hash SHA-256 do .7z
-- >     Dados_Processados_senha.txt  a senha do .7z
--
-- A saída padrão e a de erro dos programas vão para o log da demanda, em
-- 'ambDirLogs' (ver "Etapas.Programa").
module Execucao
  ( executarDemanda
  ) where

import Control.Concurrent.STM (atomically, writeTVar)
import qualified Control.Exception as EX
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (defaultTimeLocale, formatTime, getCurrentTime, getTimeZone, utcToLocalTime)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, listDirectory, removeDirectory)
import System.FilePath ((</>))

import Ambiente
import ArquivosDemanda (arquivoLogDemanda)
import ConfigWorker (ConfigWorker (..))
import Domain.Protocol
import Domain.Types
import Etapas.Compactacao (compactarResultados)
import Etapas.Contexto
import Etapas.IPED (executarIPED)
import Etapas.PA (executarPA)
import Log (registrar)
import PacoteLogs (montarPacoteLogs)
import Pendentes (gravarPendente)
import Util (tentar)

executarDemanda :: Ambiente -> Demanda -> IO ()
executarDemanda amb demanda = do
  inicio <- getCurrentTime
  nome <- nomeDaPasta demanda
  let did = demandaId demanda
      cfg = ambConfig amb
      ctx = Contexto
        { ctxAmbiente = amb
        , ctxDemanda = demanda
        , ctxPasta = cfgPastaDemandas cfg </> nome
        , ctxArquivoLog = arquivoLogDemanda (ambDirLogs amb) did
        }
      pasta = ctxPasta ctx

      -- Grava em disco antes de enviar, para o resultado sobreviver a uma queda
      -- de conexão (ver módulo 'Pendentes').
      reportar msg = do
        gravarPendente (ambDirPendentes amb) did msg
        enviarSePossivel amb msg

      falhar motivo = do
        anotar ctx ("falhou: " <> motivo)
        reportar (DemandaFalhou did motivo)

      -- Problema da máquina, não da demanda: ela volta para a fila e o worker
      -- fica indisponível por um tempo (ver 'pausarPorProblemaDeAmbiente').
      recusar motivo = do
        anotar ctx ("devolvida à fila por problema de ambiente: " <> motivo)
        removerSeVazia pasta
        pausarPorProblemaDeAmbiente amb motivo
        reportar (DemandaRecusada did motivo)

  -- O 'finally' garante a volta a Livre em qualquer saída, inclusive exceções
  -- assíncronas (ex.: killThread), para o worker nunca ficar preso em Ocupada.
  (`EX.finally` atomically (writeTVar (ambEstado amb) Livre)) $ do
    anotar ctx ("pasta " <> T.pack pasta <> ", log em " <> T.pack (ctxArquivoLog ctx))

    -- Exceções (ex.: config.ini bloqueado, executável removido depois da
    -- inicialização) são capturadas e viram falha.
    resultado <- tentar $
      comoFalha (prepararPasta pasta) >>? \() ->
      executarPA ctx >>? \ufdr ->
      executarIPED ctx ufdr >>? \() ->
      compactarResultados ctx

    -- Antes do resultado final: depois dele o orquestrador já pode enviar outra
    -- demanda a este worker. Um problema aqui não afeta o resultado.
    pacote <- tentar (montarPacoteLogs (cfgCompactador cfg) (ambDirLogs amb) (ambDirPendentes amb) did inicio (ctxArquivoLog ctx))
    arquivoPacote <- case pacote of
      Right (Right arquivo) -> Just arquivo <$ anotar ctx ("logs reunidos em " <> T.pack arquivo)
      Right (Left e) -> Nothing <$ anotar ctx ("os logs não puderam ser reunidos: " <> e)
      Left e -> Nothing <$ anotar ctx ("os logs não puderam ser reunidos: " <> T.pack (show e))

    case resultado of
      Left e -> falhar ("Erro inesperado na execução: " <> T.pack (show e))
      Right (Left (Falha motivo)) -> falhar motivo
      Right (Left (Recusa motivo)) -> recusar motivo
      Right (Right ()) -> do
        anotar ctx "processamento concluído."
        -- Relativo à pasta de demandas: o orquestrador o resolve com a raiz dele
        reportar (DemandaConcluida did (CaminhoCompartilhado (T.pack nome)))

    mapM_ (enviarLogsSePossivel amb did) arquivoPacote

-- | Ex.: demanda-12_20261130-101500, com a data de criação no horário local. A
-- data torna o nome único mesmo se os ids recomeçarem (banco recriado), e é
-- sempre a mesma para a demanda.
nomeDaPasta :: Demanda -> IO FilePath
nomeDaPasta demanda = do
  let criada = demandaCriadaEm demanda
  fuso <- getTimeZone criada
  pure $ "demanda-" <> show (unDemandaId (demandaId demanda))
    <> "_" <> formatTime defaultTimeLocale "%Y%m%d-%H%M%S" (utcToLocalTime fuso criada)

-- | Cria a pasta da demanda. Uma pasta que já tenha conteúdo não é usada, para
-- nunca gravar por cima de um processamento anterior.
prepararPasta :: FilePath -> IO (Either Text ())
prepararPasta pasta = do
  existe <- doesDirectoryExist pasta
  conteudo <- if existe then listDirectory pasta else [] <$ createDirectoryIfMissing True pasta
  pure $ if null conteudo
    then Right ()
    else Left ("a pasta da demanda já existe e não está vazia: " <> T.pack pasta)

-- | Remove a pasta da demanda se ela estiver vazia, para que a próxima
-- tentativa (talvez em outro worker) não a encontre já existente.
removerSeVazia :: FilePath -> IO ()
removerSeVazia pasta = do
  r <- tentar $ do
    existe <- doesDirectoryExist pasta
    vazia <- if existe then null <$> listDirectory pasta else pure False
    if vazia then removeDirectory pasta else pure ()
  case r of
    Left e -> registrar "Execução" ("não foi possível remover a pasta vazia " <> T.pack pasta <> ": " <> T.pack (show e))
    Right () -> pure ()
