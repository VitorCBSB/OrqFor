-- | Estado compartilhado do orquestrador: o banco e os workers conectados.
-- As regras de transição da situação de cada worker ficam em "SituacaoWorker";
-- aqui elas são aplicadas sobre o mapa de workers, em STM.
module AppState
  ( AppState (..)
  , ConexaoWorker (..)
  , novoAppState
  , registrarWorkerSTM
  , removerWorkerSTM
  , reservarWorkerLivreSTM
  , cancelarDespachoSTM
  , aplicarHeartbeatSTM
  , confirmarDemandaSTM
  , recusarDemandaSTM
  , liberarWorkerSTM
  , listarWorkersConectadosSTM
  , estadosWorkersConectadosSTM
  ) where

import Control.Concurrent.STM
import Data.Text (Text)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import Data.Unique (Unique)
import qualified Network.WebSockets as WS

import Database (DBPool)
import Domain.Types (DemandaId, EstadoWorker, WorkerId)
import SituacaoWorker

data ConexaoWorker = ConexaoWorker
  { cwConn :: WS.Connection
  , cwToken :: Unique
    -- ^ Identifica esta conexão específica. Permite que o handler de uma conexão
    -- antiga não remova do mapa o registro de uma conexão mais nova do mesmo worker.
  , cwSituacao :: SituacaoWorker
  }

data AppState = AppState
  { stDb :: DBPool
  , stWorkersAtivos :: TVar (Map WorkerId ConexaoWorker)
  , stDirLogsDemandas :: FilePath
    -- ^ Pacotes de logs das demandas (ver "LogsDemandas")
  , stPastaCompartilhada :: Maybe FilePath
    -- ^ Raiz da pasta compartilhada, se configurada (ver "ConfigOrquestrador")
  }

novoAppState :: DBPool -> FilePath -> Maybe FilePath -> IO AppState
novoAppState pool dirLogs pastaCompartilhada = do
  workers <- newTVarIO Map.empty
  pure (AppState pool workers dirLogs pastaCompartilhada)

-- | Registra a conexão do worker. Se já havia uma conexão registrada com o mesmo
-- id, ela é substituída e devolvida, para que o chamador possa encerrá-la.
registrarWorkerSTM :: AppState -> WorkerId -> WS.Connection -> EstadoWorker -> Unique -> STM (Maybe WS.Connection)
registrarWorkerSTM st wid conn estado token = do
  mapa <- readTVar (stWorkersAtivos st)
  writeTVar (stWorkersAtivos st) (Map.insert wid (ConexaoWorker conn token (situacaoInicial estado)) mapa)
  pure (cwConn <$> Map.lookup wid mapa)

-- | Remove o worker do mapa somente se o registro ainda pertencer à conexão
-- identificada por 'token' (ela pode já ter sido substituída por uma nova).
removerWorkerSTM :: AppState -> WorkerId -> Unique -> STM ()
removerWorkerSTM st wid token =
  modifyTVar' (stWorkersAtivos st) $
    Map.update (\cw -> if cwToken cw == token then Nothing else Just cw) wid

-- | Escolhe um worker livre (o de menor id) entre os permitidos, reserva-o para a
-- demanda e devolve a conexão dele. A escolha e a reserva acontecem na mesma
-- transação, para que o mesmo worker não receba duas demandas.
reservarWorkerLivreSTM :: AppState -> Set WorkerId -> DemandaId -> STM (Maybe (WorkerId, WS.Connection))
reservarWorkerLivreSTM st permitidos did = do
  mapa <- readTVar (stWorkersAtivos st)
  case Map.lookupMin (Map.filter (estaLivre . cwSituacao) (Map.restrictKeys mapa permitidos)) of
    Nothing -> pure Nothing
    Just (wid, cw) -> do
      writeTVar (stWorkersAtivos st)
        (Map.insert wid cw { cwSituacao = aoDespachar did (cwSituacao cw) } mapa)
      pure (Just (wid, cwConn cw))

cancelarDespachoSTM :: AppState -> WorkerId -> STM ()
cancelarDespachoSTM st wid = ajustarSituacao st wid aoCancelarDespacho

-- | Aplica um heartbeat e devolve o estado do worker antes e depois dele
-- (Nothing se o worker não está mais registrado).
aplicarHeartbeatSTM :: AppState -> WorkerId -> EstadoWorker -> STM (Maybe (EstadoWorker, EstadoWorker))
aplicarHeartbeatSTM st wid estado = do
  mapa <- readTVar (stWorkersAtivos st)
  case Map.lookup wid mapa of
    Nothing -> pure Nothing
    Just cw -> do
      let depois = aoReceberHeartbeat estado (cwSituacao cw)
      writeTVar (stWorkersAtivos st) (Map.insert wid cw { cwSituacao = depois } mapa)
      pure (Just (swEstado (cwSituacao cw), swEstado depois))

confirmarDemandaSTM :: AppState -> WorkerId -> DemandaId -> STM ()
confirmarDemandaSTM st wid did = ajustarSituacao st wid (aoConfirmarDemanda did)

recusarDemandaSTM :: AppState -> WorkerId -> DemandaId -> Text -> STM ()
recusarDemandaSTM st wid did motivo = ajustarSituacao st wid (aoRecusarDemanda did motivo)

liberarWorkerSTM :: AppState -> WorkerId -> DemandaId -> STM ()
liberarWorkerSTM st wid did = ajustarSituacao st wid (aoReceberResultado did)

listarWorkersConectadosSTM :: AppState -> STM [WorkerId]
listarWorkersConectadosSTM st =
  Map.keys <$> readTVar (stWorkersAtivos st)

-- | Estado de cada worker conectado, para exibição.
estadosWorkersConectadosSTM :: AppState -> STM (Map WorkerId EstadoWorker)
estadosWorkersConectadosSTM st =
  Map.map (swEstado . cwSituacao) <$> readTVar (stWorkersAtivos st)

-- | Aplica uma transição à situação de um worker, se ele estiver conectado.
ajustarSituacao :: AppState -> WorkerId -> (SituacaoWorker -> SituacaoWorker) -> STM ()
ajustarSituacao st wid f =
  modifyTVar' (stWorkersAtivos st) $
    Map.adjust (\cw -> cw { cwSituacao = f (cwSituacao cw) }) wid
