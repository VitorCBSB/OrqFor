{-# LANGUAGE OverloadedStrings #-}

-- | O que as etapas da execução de uma demanda compartilham (ver "Execucao"):
-- a demanda e onde ela é processada, o registro no log e o encadeamento de
-- passos que podem falhar.
module Etapas.Contexto
  ( Contexto (..)
  , ctxDemandaId
  , anotar
  , etapa
  , Desfecho (..)
  , Passo
  , comoFalha
  , (>>?)
  ) where

import Data.Text (Text)
import qualified Data.Text as T

import Ambiente (Ambiente, enviarSePossivel)
import Domain.Protocol (MsgDoWorker (AtualizacaoEtapa))
import Domain.Types (Demanda (..), DemandaId, EtapaProcessamento)
import Log (exibirDemanda, registrar)

data Contexto = Contexto
  { ctxAmbiente   :: Ambiente
  , ctxDemanda    :: Demanda
  , ctxPasta      :: FilePath
    -- ^ Pasta da demanda, onde ficam os resultados
  , ctxArquivoLog :: FilePath
    -- ^ Log da demanda, com a saída de todos os programas (ver "ArquivosDemanda")
  }

ctxDemandaId :: Contexto -> DemandaId
ctxDemandaId = demandaId . ctxDemanda

-- | Linha no log do worker, identificada pela demanda.
anotar :: Contexto -> Text -> IO ()
anotar ctx texto = registrar "Execução" ("Demanda " <> exibirDemanda (ctxDemandaId ctx) <> ": " <> texto)

-- | Informa ao orquestrador a etapa em que a demanda está.
etapa :: Contexto -> EtapaProcessamento -> IO ()
etapa ctx e = do
  anotar ctx ("etapa " <> T.pack (show e))
  enviarSePossivel (ctxAmbiente ctx) (AtualizacaoEtapa (ctxDemandaId ctx) e)

-- | Por que a execução parou antes do fim.
data Desfecho
  = Falha Text   -- ^ a demanda falhou: vai para ERRO
  | Recusa Text  -- ^ problema da máquina: a demanda volta para a fila

-- | Um passo da execução: termina com um valor ou com o motivo da parada.
type Passo a = IO (Either Desfecho a)

-- | Um passo cujo erro é uma falha da demanda.
comoFalha :: IO (Either Text a) -> Passo a
comoFalha = fmap (either (Left . Falha) Right)

-- | Encadeia passos que podem falhar com um motivo: o segundo só roda se o
-- primeiro tiver sucesso, e recebe o resultado dele.
(>>?) :: IO (Either e a) -> (a -> IO (Either e b)) -> IO (Either e b)
m >>? f = m >>= either (pure . Left) f
infixr 1 >>?
