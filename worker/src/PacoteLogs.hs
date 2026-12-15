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

import Control.Monad (filterM, forM)
import qualified Data.ByteString as BS
import Data.Char (toLower)
import Data.List (isPrefixOf, isSuffixOf, maximumBy)
import Data.Ord (comparing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import Data.Time (UTCTime)
import System.Directory
  ( doesDirectoryExist, doesFileExist, getModificationTime, getTemporaryDirectory
  , listDirectory, removeFile, renameFile )
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath (takeExtension, (</>))
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)

import ArquivosDemanda (arquivoLeiaMe, ehCapturaDaDemanda)
import ConfigWorker (Programa (..))
import Domain.Types (DemandaId (..), TipoWorker (..))
import Pendentes (arquivoLogsPendentes)
import Util (tentar)

-- | Monta o pacote na pasta de pendentes (ver "Pendentes") e devolve o caminho
-- dele. O .zip é criado pelo 7-Zip que o worker já usa para os resultados.
montarPacoteLogs
  :: Programa    -- ^ 7-Zip
  -> TipoWorker  -- ^ a etapa feita por este worker: define quais logs entram
  -> FilePath    -- ^ pasta dos logs das demandas
  -> FilePath    -- ^ pasta de pendentes
  -> DemandaId
  -> UTCTime     -- ^ início da demanda
  -> FilePath    -- ^ log da demanda
  -> IO (Either Text FilePath)
montarPacoteLogs compactador tipo dirLogs dirPendentes did inicio arquivoLog = do
  existeLog <- doesFileExist arquivoLog
  -- As capturas de tela e o log do Physical Analyzer só existem no worker de PA;
  -- o log do IPED, só no de IPED
  (capturas, logEtapa) <- case tipo of
    WorkerPA -> (,) <$> capturasDaDemanda dirLogs did <*> (Just . ("Physical Analyzer",) <$> localizarLogPA inicio)
    WorkerIPED -> (,) [] . Just . ("IPED",) <$> localizarLogIped arquivoLog inicio
  let faltas = [ "Log da demanda não encontrado: " <> T.pack arquivoLog <> "." | not existeLog ]
            <> [ "Log do " <> programa <> " não encontrado: " <> m <> "." | Just (programa, Left m) <- [logEtapa] ]
      arquivos = [ arquivoLog | existeLog ] <> capturas <> [ a | Just (_, Right a) <- [logEtapa] ]
      leiaMe = arquivoLeiaMe dirLogs did
      destino = arquivoLogsPendentes dirPendentes did
      temporario = destino <> ".tmp"
  -- UTF-8 com BOM, para o Bloco de Notas mostrar os acentos
  incluidos <- if null faltas
    then pure arquivos
    else do
      BS.writeFile leiaMe (BS.pack [0xEF, 0xBB, 0xBF] <> TE.encodeUtf8 (T.unlines faltas))
      pure (arquivos <> [leiaMe])
  _ <- tentar (removeFile temporario)
  -- -ssw: lê também arquivos ainda abertos por outro programa; -bso0 -bsp0: sem
  -- mensagens nem progresso na saída. Nos arquivos com caminho completo, o
  -- 7-Zip guarda só o nome.
  r <- tentar $ readCreateProcessWithExitCode
         (proc (progExecutavel compactador)
               (progArgumentos compactador <> ["a", "-tzip", "-ssw", "-bso0", "-bsp0", temporario] <> incluidos))
           { cwd = Just dirLogs }
         ""
  _ <- if null faltas then pure (Right ()) else tentar (removeFile leiaMe)
  case r of
    Left e -> pure (Left ("não foi possível executar o 7-Zip: " <> T.pack (show e)))
    -- Código 1 é aviso (ex.: um arquivo não pôde ser lido); o pacote é gerado
    Right (ExitFailure c, _, erro) | c > 1 ->
      pure (Left ("o 7-Zip terminou com o código " <> T.pack (show c) <> ": " <> T.strip (T.pack erro)))
    Right _ -> do
      renameFile temporario destino
      pure (Right destino)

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
-- se ele não o indicou (ex.: falhou antes), o IPED-*.log mais recente da pasta
-- temporária, onde o IPED grava os logs.
localizarLogIped :: FilePath -> UTCTime -> IO (Either Text FilePath)
localizarLogIped arquivoLog inicio = do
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
      nomes <- listDirectory temp
      let candidatos = [ temp </> n | n <- nomes, "IPED-" `isPrefixOf` n, ".log" `isSuffixOf` map toLower n ]
      maybe (Left ("o IPED não indicou o log e nenhum IPED-*.log em " <> T.pack temp
                   <> " foi modificado depois do início da demanda"))
            Right
        <$> maisRecenteDesde inicio candidatos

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
