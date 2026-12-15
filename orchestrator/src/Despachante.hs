{-# LANGUAGE OverloadedStrings #-}

-- | Distribuição das demandas da fila para os workers livres.
module Despachante
  ( loopDespachante
  ) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.STM (atomically)
import qualified Control.Exception as EX
import Control.Monad (forM_, forever)
import qualified Data.Aeson as Aeson
import qualified Data.Text as T
import Data.Time (getCurrentTime)
import qualified Network.WebSockets as WS

import AppState
import Database
  ( ProximaDemanda (..)
  , atribuirDemandaWorkerDB
  , buscarProximaDemandaFilaDB
  , devolverDemandaParaFilaDB
  , listarWorkersAtivosDB
  , registrarFalhaDemandaDB
  )
import Domain.Protocol (MsgParaWorker (IniciarDemanda))
import Domain.Types
import EstadoDemanda (filaDoTipo)
import Log (exibirDemanda, registrar)
import Util (tentar)

-- | A cada iteração, procura em cada fila (a do PA e a do IPED) uma demanda e a
-- envia para o primeiro worker livre, conectado e ativo do tipo correspondente.
-- Uma falha numa fila é registrada e não impede o despacho da outra.
loopDespachante :: AppState -> IO ()
loopDespachante state = forever $ do
  threadDelay 3000000 -- 3 segundos
  forM_ [minBound .. maxBound] $ \tipo -> do
    resultado <- tentar (despacharProxima state tipo)
    case resultado of
      Left e -> registrar "Despachante" $ "Erro na fila de " <> codigoTipoWorker tipo
                  <> " (laço continua): " <> T.pack (show e)
      Right () -> pure ()

-- | Uma iteração do despachante: reserva um worker, atribui a demanda no banco
-- e a envia. Se algo falhar no meio, desfaz o que já foi feito.
despacharProxima :: AppState -> TipoWorker -> IO ()
despacharProxima state tipo = do
  mProxima <- buscarProximaDemandaFilaDB (stDb state) (filaDoTipo tipo)
  case mProxima of
    Nothing -> pure ()
    -- Sem a configuração não se sabe o perfil nem as opções pedidas. A demanda
    -- vai para ERRO; se ficasse na fila, seria buscada de novo a cada iteração
    -- e bloquearia as demais.
    Just (ConfigIlegivel did erro) -> do
      agora <- getCurrentTime
      let motivo = "A configuração gravada da demanda não pôde ser lida (" <> erro
                   <> "). Submeta a demanda novamente."
      registrarFalhaDemandaDB (stDb state) did motivo agora
      registrar "Despachante" $ "Demanda " <> exibirDemanda did <> " marcada como erro: " <> motivo
    Just (ProximaDemanda demanda) -> do
      let did = demandaId demanda
      -- Lido a cada despacho, para que ativar ou desativar um worker pela linha
      -- de comando valha sem reiniciar o orquestrador
      ativos <- listarWorkersAtivosDB (stDb state) tipo
      -- Reserva o worker no STM para evitar envio duplo
      mWorkerLivre <- atomically $ reservarWorkerLivreSTM state ativos did
      case mWorkerLivre of
        Nothing -> pure () -- Nenhum worker livre no momento
        Just (wid@(WorkerId widTexto), conn) -> do
          agora <- getCurrentTime
          -- Passo 1: atribuição no banco. Se falhar, nada foi enviado e o worker
          -- continua utilizável: libera a reserva e propaga o erro.
          atribuido <- tentar (atribuirDemandaWorkerDB (stDb state) did wid tipo agora)
          case atribuido of
            Left e -> do
              atomically $ cancelarDespachoSTM state wid
              EX.throwIO e
            Right () -> pure ()
          registrar "Despachante" $ "Enviando demanda " <> exibirDemanda did <> " para " <> widTexto
          -- Passo 2: envio. Se falhar, a conexão provavelmente caiu; devolve a
          -- demanda para a fila. O worker permanece reservado até o handler da
          -- conexão removê-lo do mapa (ou até o próximo heartbeat dele).
          enviado <- tentar (WS.sendTextData conn (Aeson.encode (IniciarDemanda demanda)))
          case enviado of
            Left e -> do
              registrar "Despachante" $ "Falha ao enviar demanda " <> exibirDemanda did
                <> " para " <> widTexto <> "; devolvendo à fila: " <> T.pack (show e)
              devolverDemandaParaFilaDB (stDb state) did wid
            Right () -> pure ()
