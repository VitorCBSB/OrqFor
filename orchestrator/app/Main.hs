{-# LANGUAGE OverloadedStrings #-}

module Main where

import Control.Concurrent (forkIO)
import Control.Exception (SomeException, displayException, fromException)
import Control.Monad (void)
import qualified Data.Text as T
import qualified Network.Wai.Handler.Warp as Warp
import Network.Wai.Handler.WebSockets (websocketsOr)
import qualified Network.WebSockets as WS
import Options.Applicative
import System.Exit (exitFailure)
import System.IO.Error (ioeGetErrorString, isUserError)
import System.IO (BufferMode (LineBuffering), hSetBuffering, hSetEncoding, stderr, stdout, utf8)
import Web.Scotty (scottyApp)

import AppState (novoAppState)
import ConfigOrquestrador (ConfigOrquestrador (..), OrigemConfig (..), obterConfig)
import Configuracao (portaOrquestrador)
import Database (inicializarBanco)
import Despachante (loopDespachante)
import Diretorios (Componente (Orquestrador), diretoriosDe)
import Domain.Protocol (versaoProtocolo)
import Log (registrar)
import Reconciliacao (loopVarreduraOrfas)
import Util (tentar)
import Web.Rotas (routes)
import Ws (limiteSilencioSegundos, wsHandler)

newtype Opcoes = Opcoes
  { optConfig :: Maybe FilePath
  }

opcoes :: ParserInfo Opcoes
opcoes = info (parser <**> helper) (fullDesc <> progDesc "Orquestrador do processamento forense.")
  where
    parser = Opcoes
      <$> optional (strOption (long "config" <> metavar "ARQUIVO"
             <> help "Arquivo de configuração. Sem esta opção, lê orquestrador.json da pasta de \
                     \configuração do sistema, se existir."))

main :: IO ()
main = do
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  -- Logs imediatos mesmo quando a saída é redirecionada (arquivo, pipe, journald)
  hSetBuffering stdout LineBuffering
  -- Depois das codificações, para que a ajuda (--help) saia com acentos
  opts <- execParser opcoes

  diretorios <- diretoriosDe Orquestrador
  resultado <- obterConfig diretorios (optConfig opts)
  cfg <- case resultado of
    Left erro -> do
      registrar "Configuração" erro
      exitFailure
    Right (cfg, origem) -> do
      registrar "Configuração" $ case origem of
        DoArquivo caminho -> "Lida de " <> T.pack caminho
        PadraoSemArquivo caminho -> "Sem " <> T.pack caminho <> "; usando os valores padrão"
      pure cfg
  registrar "Orquestrador" $ "Banco de dados: " <> T.pack (cfgBanco cfg)
  pool <- tentar (inicializarBanco (cfgBanco cfg)) >>= \case
    Right pool -> pure pool
    Left e -> do
      registrar "Banco" $ T.pack (mensagemDeErro e)
      exitFailure
  state <- novoAppState pool

  registrar "Orquestrador" $ "Escutando HTTP e WebSocket em 0.0.0.0:" <> T.pack (show portaOrquestrador)
    <> " (protocolo versão " <> T.pack (show versaoProtocolo) <> ")"

  app <- scottyApp $ routes state

  -- Loop que verifica demandas e aloca para máquinas livres
  void $ forkIO (loopDespachante state)

  -- Loop que marca como erro as demandas de workers que sumiram
  void $ forkIO (loopVarreduraOrfas state)

  -- Warp escuta em todas as interfaces (0.0.0.0) na porta configurada. O timeout de
  -- inatividade do Warp (padrão 30 s) também derruba conexões WebSocket; ele fica
  -- 15 s acima de 'limiteSilencioSegundos' para que a detecção de worker morto
  -- seja a da aplicação, que registra o motivo no log.
  let configWarp = Warp.setPort portaOrquestrador
                 $ Warp.setTimeout (limiteSilencioSegundos + 15) Warp.defaultSettings
  Warp.runSettings configWarp $
    websocketsOr WS.defaultConnectionOptions (wsHandler state) app

-- | Texto da exceção para o log, sem o "user error (...)" que o 'show' acrescenta
-- às mensagens de 'userError'.
mensagemDeErro :: SomeException -> String
mensagemDeErro e = case fromException e of
  Just erro | isUserError erro -> ioeGetErrorString erro
  _ -> displayException e
