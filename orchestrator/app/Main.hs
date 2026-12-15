{-# LANGUAGE OverloadedStrings #-}

module Main where

import Control.Concurrent (forkIO)
import Control.Exception (SomeException, displayException, fromException)
import Control.Monad (void)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import qualified Network.Wai.Handler.Warp as Warp
import Network.Wai.Handler.WebSockets (websocketsOr)
import qualified Network.WebSockets as WS
import Options.Applicative
import System.Exit (exitFailure)
import System.FilePath (takeDirectory, (</>))
import System.IO.Error (ioeGetErrorString, isUserError)
import System.IO (BufferMode (LineBuffering), hSetBuffering, hSetEncoding, stderr, stdout, utf8)
import Web.Scotty (scottyApp)

import AppState (novoAppState)
import CadastroWorkers (ComandoWorker (..), executarComandoWorker)
import ConfigOrquestrador (ConfigOrquestrador (..), OrigemConfig (..), obterConfig)
import Configuracao (portaOrquestrador)
import Database (DBPool, inicializarBanco)
import Despachante (loopDespachante)
import Diretorios (Componente (Orquestrador), diretoriosDe)
import Domain.Protocol (versaoProtocolo)
import Domain.Types (tipoWorkerDoCodigo)
import Log (registrar)
import Reconciliacao (loopVarreduraOrfas)
import Util (tentar)
import Web.Rotas (routes)
import Ws (limiteSilencioSegundos, wsHandler)

data Opcoes = Opcoes
  { optConfig  :: Maybe FilePath
  , optComando :: Maybe ComandoWorker
    -- ^ Sem comando, inicia o servidor
  }

opcoes :: ParserInfo Opcoes
opcoes = info (parser <**> helper)
  (fullDesc <> progDesc "Orquestrador do processamento forense. Sem comando, inicia o servidor.")
  where
    parser = Opcoes
      <$> optional (strOption (long "config" <> metavar "ARQUIVO"
             <> help "Arquivo de configuração. Sem esta opção, lê orquestrador.json da pasta de \
                     \configuração do sistema, se existir."))
      <*> optional (hsubparser (command "worker" (info comandoWorker (progDesc "Cadastro dos workers"))))
    comandoWorker = hsubparser $
         command "adicionar" (info (Adicionar <$> argId <*> argTipo) (progDesc "Cadastra um worker, já ativo"))
      <> command "listar" (info (pure Listar) (progDesc "Lista os workers cadastrados"))
      <> command "ativar" (info (Ativar <$> argId) (progDesc "Volta a enviar demandas ao worker"))
      <> command "desativar" (info (Desativar <$> argId)
           (progDesc "Deixa de enviar demandas novas ao worker; ele ainda pode se conectar e \
                     \entregar resultados pendentes"))
    argId = strArgument (metavar "ID" <> help "Id do worker (o campo \"workerId\" do worker.json)")
    argTipo = option (eitherReader lerTipo)
      (long "tipo" <> metavar "pa|iped" <> help "O que o worker processa (o campo \"tipo\" do worker.json)")
    lerTipo texto = maybe (Left "use \"pa\" ou \"iped\"") Right (tipoWorkerDoCodigo (T.pack texto))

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
  case optComando opts of
    -- Ao lado do banco, para ficarem juntos em backups e mudanças de servidor
    Nothing -> iniciarServidor pool (takeDirectory (cfgBanco cfg) </> "logs-demandas") (cfgPastaCompartilhada cfg)
    Just comando -> executarComandoWorker pool comando >>= \case
      Right texto -> TIO.putStrLn texto
      Left erro -> do
        TIO.hPutStrLn stderr erro
        exitFailure

iniciarServidor :: DBPool -> FilePath -> Maybe FilePath -> IO ()
iniciarServidor pool dirLogsDemandas pastaCompartilhada = do
  registrar "Orquestrador" $ case pastaCompartilhada of
    Just raiz -> "Pasta compartilhada em " <> T.pack raiz
    Nothing -> "Sem pasta compartilhada configurada: o caminho das demandas não é conferido no envio"
  registrar "Orquestrador" $ "Logs das demandas em " <> T.pack dirLogsDemandas
  state <- novoAppState pool dirLogsDemandas pastaCompartilhada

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
