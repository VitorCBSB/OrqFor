{-# LANGUAGE OverloadedStrings #-}

-- | Pacote .zip com os logs da etapa de uma demanda feita por este worker,
-- enviado ao orquestrador, que junta os pacotes das etapas (PA e IPED) para
-- download pela interface Web. Contém:
--
-- * o log da demanda neste worker (saída de todos os programas executados);
-- * no worker de PA, as capturas de tela feitas quando o Physical Analyzer
--   falhou e o log do Physical Analyzer;
-- * no worker de IPED, o log do IPED, que o worker manda o IPED gravar na pasta
--   de logs (ver "ArquivosDemanda");
-- * um LEIA-ME, se algum desses não foi encontrado.
--
-- Os logs do Physical Analyzer e do IPED só entram se tiverem sido modificados
-- depois do início da demanda, para que um log de outra execução nunca seja
-- entregue como se fosse desta.
module PacoteLogs
  ( montarPacoteLogs
  ) where

import Codec.Archive.Zip (addEntryToArchive, emptyArchive, fromArchive, toEntry)
import Control.Monad (filterM, forM)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Char (toLower)
import Data.List (isPrefixOf, maximumBy)
import Data.Ord (comparing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (UTCTime)
import Data.Time.Clock.POSIX (getPOSIXTime, utcTimeToPOSIXSeconds)
import System.Directory
  ( doesDirectoryExist, doesFileExist, getModificationTime, listDirectory, renameFile )
import System.Environment (lookupEnv)
import System.FilePath (takeExtension, takeFileName, (</>))

import ArquivosDemanda (arquivoLogIped, ehCapturaDaDemanda, nomeLeiaMe)
import Domain.Types (DemandaId (..), TipoWorker (..))
import Pendentes (arquivoLogsPendentes)
import Util (tentar)

-- | Monta o pacote na pasta de pendentes (ver "Pendentes") e devolve o caminho
-- dele. Cada arquivo é lido inteiro de uma vez, para ficar aberto o mínimo
-- possível; um arquivo que não puder ser lido (ex.: ainda aberto com bloqueio
-- por outro programa) fica de fora, com o motivo no LEIA-ME.
montarPacoteLogs
  :: TipoWorker  -- ^ a etapa feita por este worker: define quais logs entram
  -> FilePath    -- ^ pasta dos logs das demandas
  -> FilePath    -- ^ pasta de pendentes
  -> DemandaId
  -> UTCTime     -- ^ início da demanda
  -> FilePath    -- ^ log da demanda
  -> IO (Either Text FilePath)
montarPacoteLogs tipo dirLogs dirPendentes did inicio arquivoLog = do
  existeLog <- doesFileExist arquivoLog
  -- As capturas de tela e o log do Physical Analyzer só existem no worker de PA;
  -- o log do IPED, só no de IPED
  (capturas, logEtapa) <- case tipo of
    WorkerPA -> (,) <$> capturasDaDemanda dirLogs did <*> (Just . ("Physical Analyzer",) <$> localizarLogPA inicio)
    WorkerIPED -> (,) [] . Just . ("IPED",) <$> localizarLogIped (arquivoLogIped dirLogs did) inicio
  let encontrados = [ arquivoLog | existeLog ] <> capturas <> [ a | Just (_, Right a) <- [logEtapa] ]
  lidos <- forM encontrados $ \arquivo -> (arquivo,) <$> tentar (lerEntrada arquivo)
  agora <- getPOSIXTime
  let faltas = [ "Log da demanda não encontrado: " <> T.pack arquivoLog <> "." | not existeLog ]
            <> [ "Log do " <> programa <> " não encontrado: " <> m <> "." | Just (programa, Left m) <- [logEtapa] ]
            <> [ "Não foi possível ler " <> T.pack arquivo <> ": " <> T.pack (show e) <> "." | (arquivo, Left e) <- lidos ]
      -- UTF-8 com BOM, para o Bloco de Notas mostrar os acentos
      leiaMe = [ toEntry (nomeLeiaMe did) (floor agora)
                   (BL.fromStrict (BS.pack [0xEF, 0xBB, 0xBF] <> TE.encodeUtf8 (T.unlines faltas)))
               | not (null faltas) ]
      entradas = [ entrada | (_, Right entrada) <- lidos ] <> leiaMe
      destino = arquivoLogsPendentes dirPendentes did
      temporario = destino <> ".tmp"
  gravado <- tentar $ do
    BL.writeFile temporario (fromArchive (foldr addEntryToArchive emptyArchive entradas))
    renameFile temporario destino
  pure $ case gravado of
    Left e -> Left ("não foi possível gravar o pacote: " <> T.pack (show e))
    Right () -> Right destino
  where
    -- No pacote, cada arquivo leva só o nome, com a data de modificação original
    lerEntrada arquivo = do
      conteudo <- BS.readFile arquivo
      modificado <- getModificationTime arquivo
      pure (toEntry (takeFileName arquivo) (floor (utcTimeToPOSIXSeconds modificado)) (BL.fromStrict conteudo))

-- | Capturas de tela da demanda (ver "ArquivosDemanda").
capturasDaDemanda :: FilePath -> DemandaId -> IO [FilePath]
capturasDaDemanda dirLogs did = do
  nomes <- listDirectory dirLogs
  pure [ dirLogs </> n | n <- nomes, ehCapturaDaDemanda did n ]

-- | O .log mais recente em %APPDATA%\\Cellebrite Mobile Synchronization\\UFED
-- Physical Analyzer\\Log-<versão>\\. A variável %APPDATA% já é a pasta Roaming
-- (C:\\Users\\<usuário>\\AppData\\Roaming). Todas as pastas Log-* são
-- consultadas, porque o nome muda quando o Physical Analyzer é atualizado.
localizarLogPA :: UTCTime -> IO (Either Text FilePath)
localizarLogPA inicio = do
  mRoaming <- lookupEnv "APPDATA"
  case mRoaming of
    Nothing -> pure (Left "a variável APPDATA não está definida")
    Just roaming -> do
      let base = roaming </> "Cellebrite Mobile Synchronization" </> "UFED Physical Analyzer"
      existe <- doesDirectoryExist base
      if not existe
        then pure (Left (T.pack base <> " não existe"))
        else do
          pastas <- filterM doesDirectoryExist . map (base </>) . filter ("Log-" `isPrefixOf`) =<< listDirectory base
          candidatos <- concat <$> forM pastas (\p ->
            map (p </>) . filter ((== ".log") . map toLower . takeExtension) <$> listDirectory p)
          maybe (Left ("nenhum .log em " <> T.pack (base </> "Log-*") <> " foi modificado depois do início da demanda"))
                Right
            <$> maisRecenteDesde inicio candidatos

-- | O log que o IPED gravou nesta demanda, no arquivo indicado a ele por "-log"
-- (ver "Etapas.IPED"). Se a demanda já rodou antes neste worker, o IPED
-- acrescenta ao mesmo arquivo.
localizarLogIped :: FilePath -> UTCTime -> IO (Either Text FilePath)
localizarLogIped arquivo inicio =
  maybe (Left ("o IPED não gravou em " <> T.pack arquivo <> " depois do início da demanda")) Right
    <$> maisRecenteDesde inicio [arquivo]

-- | O arquivo modificado por último, entre os que existem e foram modificados
-- a partir do instante informado.
maisRecenteDesde :: UTCTime -> [FilePath] -> IO (Maybe FilePath)
maisRecenteDesde inicio arquivos = do
  datas <- forM arquivos $ \a -> do
    existe <- doesFileExist a
    if existe then (\d -> [(a, d)]) <$> getModificationTime a else pure []
  pure $ case [ par | par@(_, d) <- concat datas, d >= inicio ] of
    [] -> Nothing
    recentes -> Just (fst (maximumBy (comparing snd) recentes))
