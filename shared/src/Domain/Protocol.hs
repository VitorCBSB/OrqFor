{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData #-}

module Domain.Protocol where

import Data.Aeson (FromJSON, ToJSON)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Aeson.Types as Aeson (parseMaybe)
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Text (Text)
import Domain.Types
import GHC.Generics (Generic)

-- | Versão do protocolo entre orquestrador e workers.
--
-- INCREMENTE este número sempre que uma mudança neste módulo (ou nos tipos de
-- "Domain.Types" usados nas mensagens) tornar o JSON incompatível com a versão
-- anterior: mensagem nova, campo novo, removido ou renomeado, construtor novo
-- num tipo enviado etc. Na dúvida, incremente. Depois, recompile e reinstale o
-- orquestrador e todos os workers: o orquestrador recusa, já no handshake, um
-- worker de outra versão, com uma mensagem que diz qual dos dois atualizar.
versaoProtocolo :: Int
versaoProtocolo = 10

-- | Lê apenas a versão de uma mensagem de handshake, sem decodificá-la
-- inteira: assim um worker de outra versão, cujo handshake pode ter outro
-- formato, ainda recebe uma recusa clara. A chave é o nome do campo
-- 'hwVersaoProtocolo' (os dois precisam continuar iguais).
versaoDoHandshake :: BL.ByteString -> Maybe Int
versaoDoHandshake mensagem = do
  Aeson.Object campos <- Aeson.decode mensagem
  valor <- KM.lookup "hwVersaoProtocolo" campos
  Aeson.parseMaybe Aeson.parseJSON valor

-- | Mensagens enviadas: Orquestrador (Linux) -> Worker (Windows)
data MsgParaWorker
  = IniciarDemanda Demanda
  | CancelarDemanda DemandaId
  | SolicitarEstado
  | HandshakeAceito 
  | HandshakeRecusado Text
    -- ^ NÃO mude o formato desta mensagem nem o de 'HandshakeAceito': são as
    -- respostas que um worker de outra versão precisa entender para saber por
    -- que foi recusado.
  | ResultadoRegistrado DemandaId
    -- ^ O resultado final ('DemandaConcluida'/'DemandaFalhou') foi gravado no
    -- banco; o worker pode descartar a cópia guardada para reenvio.
  | LogsRegistrados DemandaId
    -- ^ O pacote de logs da demanda (ver 'codificarLogsDemanda') foi gravado; o
    -- worker pode descartar a cópia guardada para reenvio.
  deriving stock (Show, Eq, Generic)

instance ToJSON MsgParaWorker
instance FromJSON MsgParaWorker

-- | Mensagens enviadas: Worker (Windows) -> Orquestrador (Linux)
data MsgDoWorker
  = HandshakeWorker
      { hwVersaoProtocolo :: Int  -- ^ 'versaoProtocolo' do worker
      , hwWorkerId    :: WorkerId
      , hwTipo        :: TipoWorker
        -- ^ Precisa ser o mesmo do cadastro do worker no orquestrador
      , hwEstadoAtual :: EstadoWorker  -- Crucial para recuperação após queda de rede
      , hwResultadosPendentes :: [DemandaId]
        -- ^ Demandas cujo resultado final ainda não foi confirmado pelo
        -- orquestrador; o worker os reenvia logo após o handshake.
      }
  | HeartbeatWorker EstadoWorker
  | DemandaAceita   -- Confirma o recebimento de 'IniciarDemanda'; o worker já está Ocupada
      { daDemandaId :: DemandaId
      }
  | AtualizacaoEtapa
      { aeDemandaId :: DemandaId
      , aeNovaEtapa :: EtapaProcessamento
      }
  | PAConcluido
      -- ^ O worker de PA terminou a parte dele: a demanda passa para a fila do
      -- IPED. Guardado para reenvio como os resultados finais.
      { pcDemandaId :: DemandaId
      , pcUfdr      :: CaminhoCompartilhado
      }
  | DemandaConcluida
      { dcDemandaId     :: DemandaId
      , dcCaminhoSaida  :: CaminhoCompartilhado
      }
  | DemandaFalhou
      { dfDemandaId :: DemandaId
      , dfMotivo    :: Text -- Ex: "Timeout no IPED". A demanda sempre vai para ERRO.
      }
  | DemandaRecusada
      -- ^ Resposta a 'IniciarDemanda' quando o worker não pode executar a demanda
      -- (ex.: a sessão gráfica ficou inutilizável). Nada foi executado; a demanda
      -- volta para a fila.
      { rcDemandaId :: DemandaId
      , rcMotivo    :: Text
      }
  deriving stock (Show, Eq, Generic)

instance ToJSON MsgDoWorker
instance FromJSON MsgDoWorker

-- | Pacote .zip com os logs de uma demanda, enviado pelo worker como mensagem
-- binária do WebSocket (as demais mensagens são JSON, em mensagens de texto):
-- 8 bytes com o id da demanda (inteiro com sinal, big-endian), seguidos do .zip.
-- O orquestrador responde 'LogsRegistrados'.
codificarLogsDemanda :: DemandaId -> BL.ByteString -> BL.ByteString
codificarLogsDemanda (DemandaId did) pacote = BB.toLazyByteString (BB.int64BE did) <> pacote

decodificarLogsDemanda :: BL.ByteString -> Maybe (DemandaId, BL.ByteString)
decodificarLogsDemanda mensagem
  | BL.length cabecalho == 8 = Just (DemandaId (fromIntegral (BL.foldl' acumular (0 :: Integer) cabecalho)), pacote)
  | otherwise = Nothing
  where
    (cabecalho, pacote) = BL.splitAt 8 mensagem
    acumular n byte = n * 256 + fromIntegral byte
