{-# LANGUAGE OverloadedStrings #-}

-- | Pacote .zip com os logs da etapa de uma demanda feita por este worker,
-- enviado ao orquestrador, que junta os pacotes das etapas (PA e IPED) para
-- download pela interface Web. Contém:
--
-- * o log da demanda neste worker (saída de todos os programas executados);
-- * no worker de PA, as capturas de tela feitas quando o Physical Analyzer
--   falhou e o log do Physical Analyzer;
-- * no worker de IPED, o log do IPED;
-- * um LEIA-ME, se algum desses não foi encontrado.
--
-- Os logs do Physical Analyzer e do IPED só entram se tiverem sido modificados
-- depois do início da demanda, para que um log de outra execução nunca seja
-- entregue como se fosse desta.
module PacoteLogs
  ( montarPacoteLogs
  , caminhoDoLogIped
  ) where

import Codec.Archive.Zip (addEntryToArchive, emptyArchive, fromArchive, toEntry)
import Control.Monad (filterM, forM)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Char (toLower)
import Data.List (isPrefixOf, isSuffixOf, maximumBy, nub)
import Data.Ord (comparing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import Data.Time (UTCTime)
import Data.Time.Clock.POSIX (getPOSIXTime, utcTimeToPOSIXSeconds)
import System.Directory
  ( doesDirectoryExist, doesFileExist, getModificationTime, getTemporaryDirectory
  , listDirectory, renameFile )
import System.Environment (lookupEnv)
import System.FilePath (takeDirectory, takeExtension, takeFileName, (</>))
import System.Info (os)

import ArquivosDemanda (ehCapturaDaDemanda, nomeLeiaMe)
import ConfigWorker (ConfigIPED (..), Funcao (..), Programa (..))
import Domain.Types (DemandaId (..))
import Pendentes (arquivoLogsPendentes)
import Util (tentar)

-- | Monta o pacote na pasta de pendentes (ver "Pendentes") e devolve o caminho
-- dele. Cada arquivo é lido inteiro de uma vez, para ficar aberto o mínimo
-- possível; um arquivo que não puder ser lido (ex.: ainda aberto com bloqueio
-- por outro programa) fica de fora, com o motivo no LEIA-ME.
montarPacoteLogs
  :: Funcao      -- ^ a etapa feita por este worker: define quais logs entram
  -> FilePath    -- ^ pasta dos logs das demandas
  -> FilePath    -- ^ pasta de pendentes
  -> DemandaId
  -> UTCTime     -- ^ início da demanda
  -> FilePath    -- ^ log da demanda
  -> IO (Either Text FilePath)
montarPacoteLogs funcao dirLogs dirPendentes did inicio arquivoLog = do
  existeLog <- doesFileExist arquivoLog
  -- As capturas de tela e o log do Physical Analyzer só existem no worker de PA;
  -- o log do IPED, só no de IPED
  (capturas, logEtapa) <- case funcao of
    ProcessaPA _ -> (,) <$> capturasDaDemanda dirLogs did <*> (Just . ("Physical Analyzer",) <$> localizarLogPA inicio)
    ProcessaIPED configIPED ->
      (,) [] . Just . ("IPED",) <$> localizarLogIped (ipedPrograma configIPED) arquivoLog inicio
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

-- | O arquivo que o IPED indica ao terminar ("Check the log at <caminho>"), ou,
-- se ele não o indicou (ex.: falhou antes), o IPED*.log mais recente das
-- pastas onde o IPED grava o log (ver 'pastasLogIped').
localizarLogIped :: Programa -> FilePath -> UTCTime -> IO (Either Text FilePath)
localizarLogIped iped arquivoLog inicio = do
  conteudo <- tentar (BS.readFile arquivoLog)
  indicado <- case either (const Nothing) (caminhoDoLogIped . TE.decodeUtf8With lenientDecode) conteudo of
    Just caminho -> do
      recente <- maisRecenteDesde inicio [caminho]
      pure recente
    Nothing -> pure Nothing
  case indicado of
    Just caminho -> pure (Right caminho)
    Nothing -> do
      temp <- getTemporaryDirectory
      let pastas = nub (pastasLogIped iped <> [temp] <> [ "/tmp" | os /= "mingw32" ])
      candidatos <- concat <$> forM pastas (\p -> do
        existe <- doesDirectoryExist p
        if not existe
          then pure []
          else (\nomes -> [ p </> n | n <- nomes, "IPED" `isPrefixOf` n, ".log" `isSuffixOf` map toLower n ])
                 <$> listDirectory p)
      maybe (Left ("o IPED não indicou o log e nenhum IPED*.log em " <> T.intercalate ", " (map T.pack pastas)
                   <> " foi modificado depois do início da demanda"))
            Right
        <$> maisRecenteDesde inicio candidatos

-- | Pastas onde o IPED grava o log quando não o indica: a pasta log da
-- instalação, ao lado do iped.jar (quando o programa é o java, com "-jar" e o
-- iped.jar nos argumentos) ou do executável (ex.: iped.sh); ou, se não puder
-- gravar nela, a pasta temporária do Java, acrescentada por 'localizarLogIped'
-- (/tmp no Linux, mesmo com TMPDIR definido; %TEMP% no Windows).
pastasLogIped :: Programa -> [FilePath]
pastasLogIped iped =
  [ takeDirectory a </> "log"
  | a <- progArgumentos iped, ".jar" `isSuffixOf` map toLower a ]
  <> [ takeDirectory (progExecutavel iped) </> "log" ]

-- | Caminho da última linha "Check the log at <caminho>" da saída do IPED.
caminhoDoLogIped :: Text -> Maybe FilePath
caminhoDoLogIped saida =
  case [ T.strip resto | linha <- T.lines saida
                       , let (_, depois) = T.breakOn marcador linha
                       , not (T.null depois)
                       , let resto = T.drop (T.length marcador) depois ] of
    [] -> Nothing
    caminhos -> case last caminhos of
      c | T.null c -> Nothing
        | otherwise -> Just (T.unpack c)
  where
    marcador = "Check the log at "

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
