{-# LANGUAGE OverloadedStrings #-}

-- | Resultados pendentes.
--
-- O resultado final de uma demanda ('DemandaConcluida'/'DemandaFalhou') é gravado
-- em disco antes de ser enviado e só é apagado quando o orquestrador responde
-- 'ResultadoRegistrado'. Assim ele sobrevive a quedas de conexão e a reinícios
-- do worker, e é reenviado a cada nova conexão até ser confirmado.
--
-- O pacote de logs de cada demanda (ver "PacoteLogs") é guardado da mesma
-- forma, como logs-<id>.zip, até o orquestrador responder 'LogsRegistrados'.
module Pendentes
  ( gravarPendente
  , listarPendentes
  , removerPendente
  , arquivoLogsPendentes
  , listarLogsPendentes
  , removerLogsPendentes
  ) where

import Control.Monad (forM)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy as BL
import Data.List (isSuffixOf, stripPrefix)
import Data.Maybe (catMaybes)
import qualified Data.Text as T
import System.Directory (listDirectory, removeFile, renameFile)
import System.FilePath ((</>))
import Text.Read (readMaybe)

import Domain.Protocol
import Domain.Types
import Log (exibirDemanda, registrar)
import Util (tentar)

arquivoPendente :: FilePath -> DemandaId -> FilePath
arquivoPendente dir (DemandaId did) = dir </> (show did <> ".json")

demandaDoResultado :: MsgDoWorker -> Maybe DemandaId
demandaDoResultado (PAConcluido did _) = Just did
demandaDoResultado (DemandaConcluida did _) = Just did
demandaDoResultado (DemandaFalhou did _) = Just did
demandaDoResultado (DemandaRecusada did _) = Just did
demandaDoResultado _ = Nothing

-- | Grava o resultado em disco. A gravação usa arquivo temporário + renomeação
-- para que um arquivo pela metade nunca seja lido como resultado. Uma falha é
-- registrada e não propagada: o resultado ainda é enviado, só sem reenvio garantido.
gravarPendente :: FilePath -> DemandaId -> MsgDoWorker -> IO ()
gravarPendente dir did msg = do
  let destino = arquivoPendente dir did
      temporario = destino <> ".tmp"
  gravado <- tentar $ do
    BL.writeFile temporario (Aeson.encode msg)
    renameFile temporario destino
  case gravado of
    Left e -> registrar "Pendentes" $ "Falha ao gravar resultado da demanda "
                <> exibirDemanda did <> " em disco (sem reenvio garantido): " <> T.pack (show e)
    Right () -> pure ()

-- | Lê os resultados ainda não confirmados. Arquivos ilegíveis são registrados e ignorados.
listarPendentes :: FilePath -> IO [(DemandaId, MsgDoWorker)]
listarPendentes dir = do
  nomes <- filter (".json" `isSuffixOf`) <$> listDirectory dir
  fmap catMaybes $ forM nomes $ \nome -> do
    conteudo <- tentar (BL.readFile (dir </> nome))
    case fmap Aeson.eitherDecode conteudo of
      Right (Right msg) | Just did <- demandaDoResultado msg -> pure (Just (did, msg))
      outro -> do
        let motivo = case outro of
              Left e -> show e
              Right (Left erro) -> erro
              Right (Right _) -> "não é um resultado de demanda"
        registrar "Pendentes" $ "Ignorando " <> T.pack nome <> ": " <> T.pack motivo
        pure Nothing

removerPendente :: FilePath -> DemandaId -> IO ()
removerPendente dir did = do
  r <- tentar (removeFile (arquivoPendente dir did))
  case r of
    Left e -> registrar "Pendentes" $ "Falha ao remover resultado confirmado: " <> T.pack (show e)
    Right () -> registrar "Pendentes" $ "Resultado da demanda " <> exibirDemanda did <> " confirmado pelo orquestrador."

arquivoLogsPendentes :: FilePath -> DemandaId -> FilePath
arquivoLogsPendentes dir (DemandaId did) = dir </> ("logs-" <> show did <> ".zip")

-- | Pacotes de logs ainda não confirmados.
listarLogsPendentes :: FilePath -> IO [(DemandaId, FilePath)]
listarLogsPendentes dir = do
  nomes <- listDirectory dir
  pure [ (DemandaId did, dir </> nome)
       | nome <- nomes
       , Just resto <- [stripPrefix "logs-" nome]
       , ".zip" `isSuffixOf` resto
       , Just did <- [readMaybe (take (length resto - 4) resto)] ]

removerLogsPendentes :: FilePath -> DemandaId -> IO ()
removerLogsPendentes dir did = do
  r <- tentar (removeFile (arquivoLogsPendentes dir did))
  case r of
    Left e -> registrar "Pendentes" $ "Falha ao remover logs confirmados: " <> T.pack (show e)
    Right () -> registrar "Pendentes" $ "Logs da demanda " <> exibirDemanda did <> " confirmados pelo orquestrador."
