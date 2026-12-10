{-# LANGUAGE OverloadedStrings #-}

-- | Etapa do Physical Analyzer: ajusta o config.ini do script AutoHotkey (ver
-- "ScriptPA"), executa o script e localiza o UFDR gerado.
module Etapas.PA
  ( executarPA
  ) where

import Control.Monad (forM)
import Data.Char (toLower)
import Data.Text (Text)
import qualified Data.Text as T
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath (takeDirectory, takeExtension, (</>))

import Ambiente (Ambiente (..))
import ConfigIni (gravarIni, lerIni)
import ConfigWorker (ConfigWorker (..), Programa (..))
import Domain.Pastas (subpastaProcessadosPA)
import Domain.Types (EtapaProcessamento (ExecutandoPA))
import Etapas.Contexto
import Etapas.Programa
import ScriptPA

-- | Devolve o caminho do UFDR gerado.
executarPA :: Contexto -> Passo FilePath
executarPA ctx =
  comoFalha (configurarScriptPA pa pasta) >>? \nomeUfdr -> do
    anotar ctx ("config.ini ajustado: SaveTo = " <> T.pack pasta <> ", ReportSubDir = " <> T.pack subpastaProcessadosPA)
    etapa ctx ExecutandoPA
    rodar ctx "Physical Analyzer" pa (takeDirectory (progExecutavel pa)) []
      opcoesPadrao { opCodigoRecusa = Just codigoSaidaProblemaAmbiente, opCapturarTela = True } >>? \() ->
      comoFalha (localizarUfdr pasta nomeUfdr) >>? \ufdr -> do
        anotar ctx ("UFDR gerado: " <> T.pack ufdr)
        pure (Right ufdr)
  where
    pa = cfgPa (ambConfig (ctxAmbiente ctx))
    pasta = ctxPasta ctx

-- | Aponta a saída do script do Physical Analyzer para a pasta da demanda e
-- devolve o nome configurado do relatório UFDR (campo FileName).
configurarScriptPA :: Programa -> FilePath -> IO (Either Text (Maybe Text))
configurarScriptPA pa pasta = do
  let ini = caminhoConfigIni (progExecutavel pa)
  arquivo <- lerIni ini
  case ajustarConfigIni pasta arquivo of
    Left e -> pure (Left (T.pack ini <> ": " <> e))
    Right ajustado -> do
      gravarIni ini ajustado
      pure (Right (nomeDoArquivoUfdr ajustado))

-- | Procura o UFDR gerado: primeiro onde o config.ini indica
-- (2_Processados_Cellebrite\<FileName>.ufdr); se não estiver lá, qualquer .ufdr
-- dentro da pasta da demanda, desde que seja um só.
localizarUfdr :: FilePath -> Maybe Text -> IO (Either Text FilePath)
localizarUfdr pasta mNome = do
  let esperado = (\n -> pasta </> subpastaProcessadosPA </> comExtensaoUfdr (T.unpack n)) <$> mNome
  achouEsperado <- maybe (pure False) doesFileExist esperado
  case esperado of
    Just caminho | achouEsperado -> pure (Right caminho)
    _ -> do
      encontrados <- arquivosUfdr pasta
      pure $ case encontrados of
        [unico] -> Right unico
        [] -> Left ("o Physical Analyzer terminou, mas nenhum arquivo .ufdr foi encontrado em " <> T.pack pasta)
        varios -> Left ("mais de um arquivo .ufdr foi encontrado em " <> T.pack pasta <> ": "
                         <> T.intercalate ", " (map T.pack varios))
  where
    comExtensaoUfdr n = if ehUfdr n then n else n <> ".ufdr"

ehUfdr :: FilePath -> Bool
ehUfdr caminho = map toLower (takeExtension caminho) == ".ufdr"

arquivosUfdr :: FilePath -> IO [FilePath]
arquivosUfdr dir = do
  nomes <- listDirectory dir
  concat <$> forM nomes (\nome -> do
    let caminho = dir </> nome
    ehPasta <- doesDirectoryExist caminho
    if ehPasta then arquivosUfdr caminho else pure [caminho | ehUfdr caminho])
