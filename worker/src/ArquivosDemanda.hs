-- | Nomes dos arquivos que o worker grava para cada demanda na pasta de logs
-- ('Ambiente.ambDirLogs'). Ficam juntos porque quem grava e quem procura esses
-- arquivos precisam concordar: o pacote de logs (ver "PacoteLogs") encontra as
-- capturas de tela pelo nome.
--
-- > demanda-<id>.log                    saída de todos os programas da demanda
-- > demanda-<id>-iped.log               log do IPED (worker de IPED)
-- > demanda-<id>_<data-hora>.png        captura de tela de uma falha
module ArquivosDemanda
  ( arquivoLogDemanda
  , arquivoLogIped
  , arquivoCaptura
  , ehCapturaDaDemanda
  , nomeLeiaMe
  ) where

import Data.List (isPrefixOf, isSuffixOf)
import Data.Time (ZonedTime, defaultTimeLocale, formatTime)
import System.FilePath ((</>))

import Domain.Types (DemandaId (..))

prefixo :: DemandaId -> String
prefixo (DemandaId did) = "demanda-" <> show did

arquivoLogDemanda :: FilePath -> DemandaId -> FilePath
arquivoLogDemanda dir did = dir </> (prefixo did <> ".log")

-- | Indicado ao IPED com "-log", para o log dele não ficar na pasta da
-- instalação, que muda conforme o IPED é instalado.
arquivoLogIped :: FilePath -> DemandaId -> FilePath
arquivoLogIped dir did = dir </> (prefixo did <> "-iped.log")

-- | Uma por tentativa: a data e a hora tornam o nome único.
arquivoCaptura :: FilePath -> DemandaId -> ZonedTime -> FilePath
arquivoCaptura dir did quando =
  dir </> (prefixo did <> "_" <> formatTime defaultTimeLocale "%Y%m%d-%H%M%S" quando <> ".png")

-- | Se o nome (sem a pasta) é de uma captura da demanda ('arquivoCaptura').
ehCapturaDaDemanda :: DemandaId -> FilePath -> Bool
ehCapturaDaDemanda did nome = (prefixo did <> "_") `isPrefixOf` nome && ".png" `isSuffixOf` nome

-- | Nome, dentro do pacote de logs, do texto que explica o que faltou nele.
nomeLeiaMe :: DemandaId -> FilePath
nomeLeiaMe did = prefixo did <> "_LEIA-ME.txt"
