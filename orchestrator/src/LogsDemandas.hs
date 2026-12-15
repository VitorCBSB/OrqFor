{-# LANGUAGE OverloadedStrings #-}

-- | Pacotes .zip com os logs das demandas, oferecidos para download na
-- interface Web. Cada worker envia o pacote da etapa que executou (ver o módulo
-- PacoteLogs do worker): o de PA e o de IPED ficam guardados separados e, a cada
-- pacote que chega, o pacote da demanda é remontado com o conteúdo dos dois, nas
-- pastas PA/ e IPED/. Uma nova tentativa de uma etapa substitui o pacote dela (o
-- log da demanda, dentro dele, acumula todas as tentativas).
module LogsDemandas
  ( caminhoLogsDemanda
  , nomeDownloadLogs
  , gravarLogsDemanda
  ) where

import Codec.Archive.Zip (Entry (..), addEntryToArchive, emptyArchive, fromArchive, toArchiveOrFail, toEntry, zEntries)
import Control.Monad (filterM)
import qualified Data.ByteString.Lazy as BL
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory (createDirectoryIfMissing, doesFileExist, renameFile)
import System.FilePath ((</>))

import Domain.Types (DemandaId (..), TipoWorker, codigoTipoWorker)

-- | O pacote da demanda, com os logs de todas as etapas.
caminhoLogsDemanda :: FilePath -> DemandaId -> FilePath
caminhoLogsDemanda dir (DemandaId did) = dir </> ("demanda-" <> show did <> ".zip")

-- | O pacote enviado pelo worker de uma etapa.
caminhoLogsEtapa :: FilePath -> DemandaId -> TipoWorker -> FilePath
caminhoLogsEtapa dir (DemandaId did) tipo =
  dir </> ("demanda-" <> show did <> "-" <> T.unpack (codigoTipoWorker tipo) <> ".zip")

-- | Nome com que o navegador salva o pacote baixado.
nomeDownloadLogs :: DemandaId -> String
nomeDownloadLogs (DemandaId did) = "logs-demanda-" <> show did <> ".zip"

-- | Guarda o pacote de uma etapa e remonta o pacote da demanda. Um pacote de
-- etapa ilegível fica de fora do pacote da demanda, com um aviso no lugar.
gravarLogsDemanda :: FilePath -> DemandaId -> TipoWorker -> BL.ByteString -> IO ()
gravarLogsDemanda dir did tipo pacote = do
  createDirectoryIfMissing True dir
  gravarAtomico (caminhoLogsEtapa dir did tipo) pacote
  existentes <- filterM (doesFileExist . caminhoLogsEtapa dir did) [minBound .. maxBound]
  etapas <- mapM (\t -> (t,) <$> BL.readFile (caminhoLogsEtapa dir did t)) existentes
  gravarAtomico (caminhoLogsDemanda dir did) (fromArchive (foldl incluirEtapa emptyArchive etapas))
  where
    -- Cada arquivo do pacote da etapa vai para a pasta dela (ex.: PA/demanda-1.log)
    incluirEtapa arquivo (t, bytes) = case toArchiveOrFail bytes of
      Right lido -> foldr (addEntryToArchive . naPasta t) arquivo (zEntries lido)
      Left erro -> addEntryToArchive
        (toEntry (pastaDaEtapa t <> "/PACOTE-ILEGIVEL.txt") 0
           (BL.fromStrict (TE.encodeUtf8 ("O pacote de logs desta etapa não pôde ser lido: " <> T.pack erro))))
        arquivo
    naPasta t entrada = entrada { eRelativePath = pastaDaEtapa t <> "/" <> eRelativePath entrada }
    pastaDaEtapa t = T.unpack (T.toUpper (codigoTipoWorker t))

-- | Grava num arquivo temporário e o renomeia, para que um download nunca
-- receba um pacote pela metade.
gravarAtomico :: FilePath -> BL.ByteString -> IO ()
gravarAtomico destino conteudo = do
  let temporario = destino <> ".tmp"
  BL.writeFile temporario conteudo
  renameFile temporario destino
