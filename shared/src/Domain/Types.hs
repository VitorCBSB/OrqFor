{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData #-}

module Domain.Types where

import Data.Aeson (FromJSON, ToJSON)
import qualified Data.Aeson as Aeson
import Data.Int (Int64)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime)
import GHC.Generics (Generic)

-- | Identificadores fortemente tipados
newtype DemandaId = DemandaId { unDemandaId :: Int64 }
  deriving stock (Show, Eq, Ord, Generic)
  deriving newtype (ToJSON, FromJSON)

newtype WorkerId = WorkerId { unWorkerId :: Text }
  deriving stock (Show, Eq, Ord, Generic)
  deriving newtype (ToJSON, FromJSON)

newtype Matricula = Matricula { unMatricula :: Text }
  deriving stock (Show, Eq, Ord, Generic)
  deriving newtype (ToJSON, FromJSON)

newtype Email = Email { unEmail :: Text }
  deriving stock (Show, Eq, Generic)
  deriving newtype (ToJSON, FromJSON)

-- | Caminho relativo à raiz da pasta compartilhada, que cada lado (orquestrador
-- e workers) conhece pelo próprio caminho local. Componentes separados por "/"
-- (ex.: "Demandas/SP_2026_3194/Celular_01" ou "Processados/SP_2026_3194").
-- Ver "Domain.Pastas".
newtype CaminhoCompartilhado = CaminhoCompartilhado { unCaminho :: Text }
  deriving stock (Show, Eq, Generic)
  deriving newtype (ToJSON, FromJSON)

-- | Dados do solicitante
data Usuario = Usuario
  { usuarioNome      :: Text
  , usuarioMatricula :: Matricula
  , usuarioEmail     :: Email
  } deriving stock (Show, Eq, Generic)

instance ToJSON Usuario
instance FromJSON Usuario

data IPEDProfile = 
  IPEDDefault
  | Blind
  | Fastmode
  | Forensic
  | Pedo
  | Triage
  deriving stock (Show, Eq, Enum, Bounded, Generic)

instance ToJSON IPEDProfile
instance FromJSON IPEDProfile

-- | Nome do perfil no IPED (opção -profile) e no formulário Web. É o único
-- lugar que conhece esses nomes.
codigoPerfil :: IPEDProfile -> Text
codigoPerfil perfil = case perfil of
  IPEDDefault -> "default"
  Blind       -> "blind"
  Fastmode    -> "fastmode"
  Forensic    -> "forensic"
  Pedo        -> "pedo"
  Triage      -> "triage"

-- | Perfil a partir do nome ('codigoPerfil'); Nothing se o nome não existe.
perfilDoCodigo :: Text -> Maybe IPEDProfile
perfilDoCodigo codigo = lookup codigo [ (codigoPerfil p, p) | p <- [minBound .. maxBound] ]

-- | Configurações específicas do processamento (IPED)
data ConfigProcessamento = ConfigProcessamento
  { perfilIPED   :: IPEDProfile
  } deriving stock (Show, Eq, Generic)

instance ToJSON ConfigProcessamento
instance FromJSON ConfigProcessamento

-- | Etapas reportadas em tempo real pelo Worker Windows durante a execução de uma
-- demanda ('AtualizacaoEtapa'). O fim da execução não é uma etapa: é informado
-- pelas mensagens 'DemandaConcluida' e 'DemandaFalhou'.
data EtapaProcessamento
  = Inicializando
  | ExecutandoPA
  | ExecutandoIPED
  | Compactando
  | CalculandoHash
  | EnviandoResultados
  deriving stock (Show, Eq, Generic)

instance ToJSON EtapaProcessamento
instance FromJSON EtapaProcessamento

-- | O que um worker processa. Cada worker faz um só tipo de tarefa: os de PA
-- rodam no Windows (precisam do dongle e de uma sessão gráfica); os de IPED, no
-- Linux.
data TipoWorker = WorkerPA | WorkerIPED
  deriving stock (Show, Eq, Ord, Enum, Bounded, Generic)

-- | Nome do tipo no worker.json, no cadastro (linha de comando) e no protocolo.
codigoTipoWorker :: TipoWorker -> Text
codigoTipoWorker WorkerPA = "pa"
codigoTipoWorker WorkerIPED = "iped"

tipoWorkerDoCodigo :: Text -> Maybe TipoWorker
tipoWorkerDoCodigo codigo = lookup codigo [ (codigoTipoWorker t, t) | t <- [minBound .. maxBound] ]

instance ToJSON TipoWorker where
  toJSON = Aeson.toJSON . codigoTipoWorker

instance FromJSON TipoWorker where
  parseJSON = Aeson.withText "TipoWorker" $ \codigo ->
    maybe (fail ("tipo de worker desconhecido: \"" <> T.unpack codigo <> "\" (use \"pa\" ou \"iped\")")) pure
      (tipoWorkerDoCodigo codigo)

-- | Estado operacional da máquina Windows
data EstadoWorker
  = Livre
  | Ocupada DemandaId
  | Indisponivel Text
    -- ^ A sessão gráfica da máquina não permite automação (ex.: tela bloqueada,
    -- sessão desconectada). O texto explica o motivo. O worker não recebe demandas.
  deriving stock (Show, Eq, Generic)

instance ToJSON EstadoWorker
instance FromJSON EstadoWorker

data SolicitacaoPericial = SolicitacaoPericial
  { numero :: Int
  , ano    :: Int
  } deriving stock (Show, Eq, Generic)

instance ToJSON SolicitacaoPericial
instance FromJSON SolicitacaoPericial

-- | Demanda enviada ao Worker para execução
data Demanda = Demanda
  { demandaId          :: DemandaId
  , demandaSolicitante :: Usuario
  , demandaSP          :: SolicitacaoPericial
  , demandaEntrada     :: CaminhoCompartilhado
    -- ^ O arquivo da evidência (Demandas/.../<nome>.ufdx ou .E01; ver
    -- "Domain.Pastas")
  , demandaEntradaIped :: Maybe CaminhoCompartilhado
    -- ^ O que o IPED processa: o UFDR gerado pelo PA, ou a própria imagem .E01.
    -- Ausente enquanto uma extração .ufdx não passou pelo PA.
  , demandaRefazDe     :: Maybe DemandaId
    -- ^ Se a demanda foi criada por "Tentar novamente", a demanda com erro que
    -- ela refaz. O worker, na primeira etapa, guarda ao lado o conteúdo parcial
    -- que essa demanda deixou na pasta de resultados.
  , demandaConfig      :: ConfigProcessamento
  , demandaUrgente     :: Bool
  , demandaCriadaEm    :: UTCTime
  } deriving stock (Show, Eq, Generic)

instance ToJSON Demanda
instance FromJSON Demanda