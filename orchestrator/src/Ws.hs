{-# LANGUAGE OverloadedStrings #-}

-- | Conexões WebSocket dos workers: verificação do caminho, handshake e
-- processamento das mensagens recebidas.
module Ws
  ( wsHandler
  , limiteSilencioSegundos
  ) where

import Control.Concurrent.STM (atomically)
import qualified Control.Exception as EX
import Control.Monad (forM_, void)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BL
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import Data.Time (getCurrentTime)
import Data.Unique (newUnique)
import qualified Network.WebSockets as WS
import System.Timeout (timeout)

import AppState
import Configuracao (caminhoWebSocket, intervaloHeartbeatSegundos)
import Database
  ( atualizarEtapaDemandaDB
  , atualizarHeartbeatWorkerDB
  , concluirDemandaDB
  , concluirPADB
  , devolverDemandaParaFilaDB
  , registrarFalhaDemandaDB
  , registrarLogsDemandaDB
  , buscarCadastroWorkerDB
  )
import Domain.Protocol
import Domain.Types
import Log (exibirDemanda, exibirEstado, registrar)
import LogsDemandas (caminhoLogsDemanda, gravarLogsDemanda)
import Reconciliacao (reconciliarNoHandshake)
import System.Directory (removeFile)
import Util (tentar)

-- | Tempo máximo, em segundos, sem nenhuma mensagem do worker antes de considerar
-- a conexão morta. Três intervalos de heartbeat toleram duas perdas seguidas.
limiteSilencioSegundos :: Int
limiteSilencioSegundos = 3 * intervaloHeartbeatSegundos

-- | Gerencia o ciclo de vida de cada Worker conectado via WebSocket
wsHandler :: AppState -> WS.ServerApp
wsHandler state pending
  | caminho /= BS8.pack caminhoWebSocket = do
      registrar "WS" $ "Conexão WebSocket recusada: caminho " <> TE.decodeUtf8With TEE.lenientDecode caminho
        <> " (esperado " <> T.pack caminhoWebSocket <> ")."
      WS.rejectRequest pending "Caminho WebSocket inválido."
  | otherwise = aceitarWorker state pending
  where
    caminho = WS.requestPath (WS.pendingRequest pending)

-- | Handshake e ciclo de vida de um worker cuja conexão chegou no caminho correto.
aceitarWorker :: AppState -> WS.PendingConnection -> IO ()
aceitarWorker state pending = do
  conn <- WS.acceptRequest pending
  WS.withPingThread conn 30 (pure ()) $ do
    rawMsg <- WS.receiveData conn :: IO BL.ByteString
    let recusarPorVersao versao = do
          let motivo = motivoVersaoIncompativel versao
          registrar "WS" $ "Conexão recusada: " <> motivo <> " Início da mensagem: " <> trechoMensagem rawMsg
          WS.sendTextData conn (Aeson.encode (HandshakeRecusado motivo))
          WS.sendClose conn ("Versão do protocolo incompatível" :: T.Text)
    -- A versão é conferida antes de decodificar o resto: o handshake de outra
    -- versão pode ter outro formato.
    case versaoDoHandshake rawMsg of
     Just v | v /= versaoProtocolo -> recusarPorVersao (Just v)
     Nothing -> recusarPorVersao Nothing
     Just _ -> case Aeson.eitherDecode rawMsg of
      Right (HandshakeWorker _ wid@(WorkerId widTexto) tipoInformado estadoInicial pendentes) -> do
        -- Um worker inativo pode se conectar (para entregar resultados pendentes),
        -- mas não recebe demandas novas (ver o despachante).
        cadastro <- buscarCadastroWorkerDB (stDb state) wid
        case cadastro of
         Nothing -> do
            registrar "WS" $ "Conexão recusada para worker não cadastrado: " <> widTexto
            WS.sendTextData conn (Aeson.encode (HandshakeRecusado "Worker não cadastrado no orquestrador."))
            WS.sendClose conn ("Recusado" :: T.Text)
         Just (_, tipoCadastrado) | tipoCadastrado /= tipoInformado -> do
            let motivo = "O worker " <> widTexto <> " está cadastrado como " <> codigoTipoWorker tipoCadastrado
                  <> ", mas se apresentou como " <> codigoTipoWorker tipoInformado
                  <> ". Corrija o campo \"tipo\" do worker.json ou o cadastro do worker."
            registrar "WS" $ "Conexão recusada: " <> motivo
            WS.sendTextData conn (Aeson.encode (HandshakeRecusado motivo))
            WS.sendClose conn ("Recusado" :: T.Text)
         Just (ativo, tipo) -> do
            agora <- getCurrentTime
            atualizarHeartbeatWorkerDB (stDb state) wid agora
            -- Precisa ocorrer ANTES de registrar o worker no STM: depois do registro
            -- o despachante pode atribuir uma demanda nova a ele, que seria
            -- confundida com uma órfã.
            reconciliarNoHandshake state wid estadoInicial pendentes
            token <- newUnique
            anterior <- atomically $ registrarWorkerSTM state wid conn estadoInicial token
            -- Reconexão do mesmo worker: encerra a conexão antiga para que o handler
            -- dela não continue alterando o estado do registro novo.
            forM_ anterior $ \antiga -> do
              registrar "WS" $ "Worker " <> widTexto <> " reconectou; encerrando conexão anterior."
              void $ tentar (WS.sendClose antiga ("Substituida por nova conexao" :: T.Text))
            registrar "WS" $ "Worker conectado e autenticado: " <> widTexto <> " | Tipo: " <> codigoTipoWorker tipo
              <> " | Estado: " <> exibirEstado estadoInicial
              <> if ativo then "" else " | INATIVO: não receberá demandas novas"
            WS.sendTextData conn (Aeson.encode HandshakeAceito)

            -- Mantém a escuta de heartbeats e garante remoção do STM ao desconectar
            loopMensagensWorker state wid tipo conn
              `EX.finally` do
                atomically $ removerWorkerSTM state wid token
                registrar "WS" $ "Worker desconectado: " <> widTexto

      outra -> do
        let detalhe = case outra of
              Left erro -> "não decodificou (" <> T.pack erro <> ")"
              Right _ -> "a primeira mensagem não é um handshake"
        registrar "WS" $ "Handshake inválido: " <> detalhe <> ". Início da mensagem: " <> trechoMensagem rawMsg
        WS.sendTextData conn (Aeson.encode (HandshakeRecusado "Handshake inválido."))
        WS.sendClose conn ("Protocolo inválido" :: T.Text)

-- | Motivo enviado a um worker de outra versão do protocolo (Nothing: o
-- handshake não informa a versão).
motivoVersaoIncompativel :: Maybe Int -> T.Text
motivoVersaoIncompativel versao = case versao of
  Nothing ->
    "O handshake não informa a versão do protocolo: o worker é anterior à verificação de \
    \versão (ou a mensagem é inválida). Atualize o worker; o orquestrador usa a versão "
      <> exibir versaoProtocolo <> "."
  Just v ->
    "Versão do protocolo incompatível: worker na versão " <> exibir v <> ", orquestrador na versão "
      <> exibir versaoProtocolo <> ". Atualize o "
      <> (if v < versaoProtocolo then "worker" else "orquestrador") <> "."
  where
    exibir = T.pack . show

-- | Recebe e processa mensagens do worker até a conexão cair ou o worker ficar
-- em silêncio por mais de 'limiteSilencioSegundos' (conexão meio aberta).
loopMensagensWorker :: AppState -> WorkerId -> TipoWorker -> WS.Connection -> IO ()
loopMensagensWorker state wid@(WorkerId widTexto) tipo conn = do
  -- Falhas de conexão (fechamento, erro de socket) encerram o laço e são
  -- registradas. Exceções assíncronas (ex.: ThreadKilled) são repropagadas.
  resultado <- tentar laco
  case resultado of
    Left e -> registrar "WS" $ "Conexão com " <> widTexto <> " encerrada: " <> T.pack (show e)
    Right () -> pure ()
  where
    laco = do
      mRaw <- timeout (limiteSilencioSegundos * 1000000) (WS.receiveDataMessage conn)
      case mRaw of
        Nothing ->
          registrar "WS" $ widTexto <> " sem mensagens há "
            <> T.pack (show limiteSilencioSegundos) <> " s; encerrando a conexão."
        Just rawData -> do
          -- Uma falha ao processar uma mensagem (ex.: erro no banco) é registrada
          -- sem derrubar a conexão.
          r <- tentar $ case rawData of
            WS.Text bytes _ -> processar bytes
            -- Só os pacotes de logs vêm em mensagens binárias
            WS.Binary bytes -> processarLogs bytes
          case r of
            Left e -> registrar "WS" $ "Erro ao processar mensagem de " <> widTexto
                        <> " (conexão mantida): " <> T.pack (show e)
            Right () -> pure ()
          laco

    processar rawData =
      case Aeson.eitherDecode rawData of
        Left erro ->
          registrar "WS" $ "Mensagem não reconhecida de " <> widTexto <> " (" <> T.pack erro
            <> "). Worker e orquestrador estão na mesma versão do protocolo? Início da mensagem: "
            <> trechoMensagem rawData
        Right HandshakeWorker{} ->
          registrar "WS" $ widTexto <> " enviou um handshake repetido; ignorado."
        Right (HeartbeatWorker estadoAtual) -> do
          agora <- getCurrentTime
          atualizarHeartbeatWorkerDB (stDb state) wid agora
          mudanca <- atomically $ aplicarHeartbeatSTM state wid estadoAtual
          -- Registra só quando o worker passa a ficar ou deixa de ficar indisponível
          case mudanca of
            Just (antes, depois@(Indisponivel _)) | not (indisponivel antes) ->
              registrar "WS" $ widTexto <> " ficou indisponível: " <> exibirEstado depois
            Just (Indisponivel _, depois) | not (indisponivel depois) ->
              registrar "WS" $ widTexto <> " voltou a ficar disponível: " <> exibirEstado depois
            _ -> pure ()

        Right (DemandaAceita did) ->
          atomically $ confirmarDemandaSTM state wid did
        Right (AtualizacaoEtapa did etapa) -> do
          aplicada <- atualizarEtapaDemandaDB (stDb state) did etapa
          registrar "WS" $
            if aplicada
              then widTexto <> " atualizou demanda " <> exibirDemanda did <> " -> " <> T.pack (show etapa)
              else widTexto <> " informou a etapa " <> T.pack (show etapa) <> " para a demanda "
                     <> exibirDemanda did <> ", que não está em execução; ignorada."

        Right (PAConcluido did ufdr) -> do
          aplicado <- concluirPADB (stDb state) did wid ufdr
          atomically $ liberarWorkerSTM state wid did
          registrar "WS" $ if aplicado
            then widTexto <> " concluiu o PA da demanda " <> exibirDemanda did <> " (UFDR em " <> unCaminho ufdr
                   <> "); ela passou para a fila do IPED."
            else widTexto <> " informou o PA concluído da demanda " <> exibirDemanda did
                   <> ", que não está mais com ele; ignorado."
          confirmarResultado did
        Right (DemandaConcluida did saida) -> do
          agora <- getCurrentTime
          concluirDemandaDB (stDb state) did saida agora
          atomically $ liberarWorkerSTM state wid did
          registrar "WS" $ widTexto <> " concluiu demanda " <> exibirDemanda did <> " em " <> unCaminho saida
          confirmarResultado did

        Right (DemandaRecusada did motivo) -> do
          -- Nada foi executado: a demanda volta para a fila e o worker passa a
          -- constar como indisponível, para não recebê-la de novo.
          devolverDemandaParaFilaDB (stDb state) did wid
          atomically $ recusarDemandaSTM state wid did motivo
          registrar "WS" $ widTexto <> " recusou a demanda " <> exibirDemanda did
            <> " (devolvida à fila): " <> motivo
          -- O worker guarda recusas para reenvio, como os resultados
          confirmarResultado did

        Right (DemandaFalhou did motivo) -> do
          agora <- getCurrentTime
          registrarFalhaDemandaDB (stDb state) did motivo agora
          atomically $ liberarWorkerSTM state wid did
          registrar "WS" $ widTexto <> " falhou na demanda " <> exibirDemanda did <> ": " <> motivo
          confirmarResultado did

    processarLogs bytes = case decodificarLogsDemanda bytes of
      Nothing ->
        registrar "WS" $ "Mensagem binária não reconhecida de " <> widTexto <> " ("
          <> T.pack (show (BL.length bytes)) <> " bytes); ignorada."
      Just (did, pacote) -> do
        let dir = stDirLogsDemandas state
        gravarLogsDemanda dir did tipo pacote
        agora <- getCurrentTime
        existe <- registrarLogsDemandaDB (stDb state) did agora
        if existe
          then registrar "WS" $ widTexto <> " enviou os logs da demanda " <> exibirDemanda did
                 <> " (" <> T.pack (show (BL.length pacote `div` 1024)) <> " KB)"
          else do
            -- Ex.: o banco foi recriado depois que o worker guardou os logs
            _ <- tentar (removeFile (caminhoLogsDe did))
            registrar "WS" $ widTexto <> " enviou logs da demanda " <> exibirDemanda did
              <> ", que não existe no banco; descartados."
        -- Confirmado também no descarte, para o worker não reenviar para sempre
        r <- tentar (WS.sendTextData conn (Aeson.encode (LogsRegistrados did)))
        case r of
          Left e -> registrar "WS" $ "Falha ao confirmar logs a " <> widTexto <> ": " <> T.pack (show e)
          Right () -> pure ()
    caminhoLogsDe = caminhoLogsDemanda (stDirLogsDemandas state)

    -- Avisa o worker que o resultado foi gravado, para ele descartar a cópia
    -- local. Só é chamado depois da gravação no banco: se ela falhar, a exceção
    -- impede a confirmação e o worker reenvia na próxima conexão. Uma falha no
    -- envio da confirmação também só causa um reenvio (a gravação é idempotente).
    confirmarResultado did = do
      r <- tentar (WS.sendTextData conn (Aeson.encode (ResultadoRegistrado did)))
      case r of
        Left e -> registrar "WS" $ "Falha ao confirmar resultado a " <> widTexto <> ": " <> T.pack (show e)
        Right () -> pure ()

indisponivel :: EstadoWorker -> Bool
indisponivel (Indisponivel _) = True
indisponivel _ = False

-- | Primeiros 200 bytes de uma mensagem, para log (sem despejar mensagens enormes).
trechoMensagem :: BL.ByteString -> T.Text
trechoMensagem msg =
  TE.decodeUtf8With TEE.lenientDecode (BL.toStrict (BL.take 200 msg))
    <> (if BL.length msg > 200 then "..." else "")
