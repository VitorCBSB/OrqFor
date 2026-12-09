-- | Pacotes .zip com os logs das demandas, enviados pelos workers (ver o módulo
-- PacoteLogs do worker) e oferecidos para download na interface Web. Ficam num
-- arquivo por demanda; uma nova tentativa da demanda substitui o pacote
-- anterior (o log da demanda, dentro dele, acumula todas as tentativas).
module LogsDemandas
  ( caminhoLogsDemanda
  , nomeDownloadLogs
  , gravarLogsDemanda
  ) where

import qualified Data.ByteString.Lazy as BL
import System.Directory (createDirectoryIfMissing, renameFile)
import System.FilePath ((</>))

import Domain.Types (DemandaId (..))

caminhoLogsDemanda :: FilePath -> DemandaId -> FilePath
caminhoLogsDemanda dir (DemandaId did) = dir </> ("demanda-" <> show did <> ".zip")

-- | Nome com que o navegador salva o pacote baixado.
nomeDownloadLogs :: DemandaId -> String
nomeDownloadLogs (DemandaId did) = "logs-demanda-" <> show did <> ".zip"

-- | Grava num arquivo temporário e o renomeia, para que um download nunca
-- receba um pacote pela metade.
gravarLogsDemanda :: FilePath -> DemandaId -> BL.ByteString -> IO ()
gravarLogsDemanda dir did conteudo = do
  createDirectoryIfMissing True dir
  let destino = caminhoLogsDemanda dir did
      temporario = destino <> ".tmp"
  BL.writeFile temporario conteudo
  renameFile temporario destino
