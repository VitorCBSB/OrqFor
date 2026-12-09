{-# LANGUAGE OverloadedStrings #-}

-- | Leitura dos arquivos de configuração em JSON (worker.json e
-- orquestrador.json). A validação do conteúdo fica com cada componente.
module ConfigJson
  ( opcoesConfig
  , lerConfigJson
  ) where

import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy as BL
import Data.Char (toLower)
import Data.Text (Text)
import qualified Data.Text as T

import Util (tentar)

-- | Campos do JSON: nome do campo sem o prefixo, com a inicial minúscula (ex.:
-- com o prefixo "cfg", cfgWorkerId -> workerId). Campos desconhecidos são
-- recusados, para que um erro de digitação não passe despercebido.
opcoesConfig :: String -> Aeson.Options
opcoesConfig prefixo = Aeson.defaultOptions
  { Aeson.fieldLabelModifier = minusculaInicial . drop (length prefixo)
  , Aeson.rejectUnknownFields = True
  }
  where
    minusculaInicial (c : cs) = toLower c : cs
    minusculaInicial [] = []

-- | Lê e decodifica o arquivo. Em caso de problema, devolve uma mensagem que
-- diz qual arquivo e o que houve.
lerConfigJson :: Aeson.FromJSON a => FilePath -> IO (Either Text a)
lerConfigJson caminho = do
  conteudo <- tentar (BL.readFile caminho)
  pure $ case conteudo of
    Left e -> Left $
      "Não foi possível ler o arquivo de configuração " <> T.pack caminho <> ": " <> T.pack (show e)
    Right bytes -> case Aeson.eitherDecode (semBom bytes) of
      Left erro -> Left $ "Arquivo de configuração " <> T.pack caminho <> " inválido: " <> T.pack erro
      Right cfg -> Right cfg
  where
    -- O Bloco de Notas e o PowerShell 5 gravam UTF-8 com BOM, que o aeson não aceita.
    semBom bytes
      | BL.take 3 bytes == BL.pack [0xEF, 0xBB, 0xBF] = BL.drop 3 bytes
      | otherwise = bytes
