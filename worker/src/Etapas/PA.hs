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

import ConfigIni (gravarIni, lerIni)
import ConfigWorker (Programa (..))
import Domain.Pastas (subpastaProcessadosPA)
import Domain.Types (Demanda (..), EtapaProcessamento (ExecutandoPA), Usuario (..))
import Etapas.Contexto
import Etapas.Programa
import ScriptPA

-- | Processa a extração informada (o .ufdx), na pasta local de trabalho, e
-- devolve o caminho do UFDR gerado nela. Só a extração é lida da pasta
-- compartilhada; o relatório é gravado no disco local (ver "Etapas.Envio").
executarPA :: Contexto -> Programa -> FilePath -> FilePath -> Passo FilePath
executarPA ctx pa trabalho evidencia =
  comoFalha (configurarScriptPA pa ajustes) >>? \nomeUfdr -> do
    anotar ctx ("config.ini ajustado: SaveTo = " <> T.pack pasta <> ", ReportSubDir = " <> T.pack subpastaProcessadosPA
                <> ", File1 = " <> T.pack evidencia <> ", ExaminerName = " <> ajExaminador ajustes)
    etapa ctx ExecutandoPA
    rodar ctx "Physical Analyzer" pa (takeDirectory (progExecutavel pa)) []
      opcoesPadrao { opCodigoRecusa = Just codigoSaidaProblemaAmbiente, opCapturarTela = True } >>? \() ->
      comoFalha (localizarUfdr pasta nomeUfdr) >>? \ufdr -> do
        anotar ctx ("UFDR gerado: " <> T.pack ufdr)
        pure (Right ufdr)
  where
    pasta = trabalho
    ajustes = AjustesScript
      { ajPastaResultado = pasta
      , ajExtracao = evidencia
      , ajExaminador = examinadorDoEmail (usuarioEmail (demandaSolicitante (ctxDemanda ctx)))
      }

-- | Ajusta o config.ini do script do Physical Analyzer para a demanda (ver
-- 'ajustarConfigIni') e devolve o nome configurado do relatório UFDR (campo FileName).
configurarScriptPA :: Programa -> AjustesScript -> IO (Either Text (Maybe Text))
configurarScriptPA pa ajustes = do
  let ini = caminhoConfigIni (progExecutavel pa)
  arquivo <- lerIni ini
  case ajustarConfigIni ajustes arquivo of
    Left e -> pure (Left (T.pack ini <> ": " <> e))
    Right ajustado -> do
      gravarIni ini ajustado
      pure (Right (nomeDoArquivoUfdr ajustado))

-- | Procura o UFDR gerado: primeiro onde o config.ini indica
-- (2_Processados_Cellebrite\<FileName>.ufdr); se não estiver lá, qualquer .ufdr
-- dentro de 2_Processados_Cellebrite, desde que seja um só.
localizarUfdr :: FilePath -> Maybe Text -> IO (Either Text FilePath)
localizarUfdr pasta mNome = do
  let esperado = (\n -> pasta </> subpastaProcessadosPA </> comExtensaoUfdr (T.unpack n)) <$> mNome
  achouEsperado <- maybe (pure False) doesFileExist esperado
  case esperado of
    Just caminho | achouEsperado -> pure (Right caminho)
    _ -> do
      let saida = pasta </> subpastaProcessadosPA
      existeSaida <- doesDirectoryExist saida
      encontrados <- if existeSaida then arquivosUfdr saida else pure []
      pure $ case encontrados of
        [unico] -> Right unico
        [] -> Left ("o Physical Analyzer terminou, mas nenhum arquivo .ufdr foi encontrado em " <> T.pack saida)
        varios -> Left ("mais de um arquivo .ufdr foi encontrado em " <> T.pack saida <> ": "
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
