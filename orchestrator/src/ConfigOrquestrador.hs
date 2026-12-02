{-# LANGUAGE OverloadedStrings #-}

-- | Configuração do orquestrador, lida de um arquivo JSON (orquestrador.json) na
-- inicialização.
--
-- Fica aqui o que varia de instalação para instalação. O que precisa ser igual
-- no worker e no orquestrador (porta, caminho do WebSocket, heartbeat) fica no
-- módulo "Configuracao" do projeto shared.
module ConfigOrquestrador
  ( ConfigOrquestrador (..)
  , OrigemConfig (..)
  , obterConfig
  ) where

import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy as BL
import Data.Char (toLower)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import System.Directory (doesFileExist)
import System.FilePath (isRelative, normalise, takeDirectory, (</>))

import Diretorios (Diretorios (..))
import Util (tentar)

-- | Exemplo de arquivo (orquestrador.json):
--
-- > {
-- >   "banco": "/var/lib/orquestrador-forense/orquestrador.db"
-- > }
newtype ConfigOrquestrador = ConfigOrquestrador
  { cfgBanco :: FilePath
    -- ^ Arquivo SQLite. Um caminho relativo é relativo à pasta do orquestrador.json.
  } deriving (Show, Generic)

-- | De onde veio a configuração, para o log da inicialização.
data OrigemConfig
  = DoArquivo FilePath
  | PadraoSemArquivo FilePath
    -- ^ Não há arquivo no local padrão (informado); valem os valores padrão

-- | Campos do JSON: nome do campo sem o prefixo (ex.: cfgBanco -> banco).
-- Campos desconhecidos são recusados, para que um erro de digitação não passe
-- despercebido.
instance Aeson.FromJSON ConfigOrquestrador where
  parseJSON = Aeson.genericParseJSON Aeson.defaultOptions
    { Aeson.fieldLabelModifier = minusculaInicial . drop (length ("cfg" :: String))
    , Aeson.rejectUnknownFields = True
    }
    where
      minusculaInicial (c : cs) = toLower c : cs
      minusculaInicial [] = []

-- | Com um caminho informado (opção @--config@), o arquivo precisa existir. Sem
-- caminho, lê o orquestrador.json da pasta de configuração, se existir; se não
-- existir, usa os valores padrão (banco na pasta de dados).
obterConfig :: Diretorios -> Maybe FilePath -> IO (Either Text (ConfigOrquestrador, OrigemConfig))
obterConfig dirs informado = case informado of
  Just caminho -> fmap (, DoArquivo caminho) <$> carregarConfig caminho
  Nothing -> do
    let caminho = dirConfiguracao dirs </> "orquestrador.json"
    existe <- doesFileExist caminho
    if existe
      then fmap (, DoArquivo caminho) <$> carregarConfig caminho
      else pure $ Right (padrao, PadraoSemArquivo caminho)
  where
    padrao = ConfigOrquestrador { cfgBanco = dirDados dirs </> "orquestrador.db" }

-- | Lê e valida o arquivo. Em caso de problema, devolve uma mensagem que explica
-- o que corrigir.
carregarConfig :: FilePath -> IO (Either Text ConfigOrquestrador)
carregarConfig caminho = do
  conteudo <- tentar (BL.readFile caminho)
  pure $ case conteudo of
    Left e -> Left $
      "Não foi possível ler o arquivo de configuração " <> T.pack caminho <> ": " <> T.pack (show e)
    Right bytes -> case Aeson.eitherDecode (semBom bytes) of
      Left erro -> Left $ "Arquivo de configuração " <> T.pack caminho <> " inválido: " <> T.pack erro
      Right cfg
        | null (cfgBanco cfg) -> Left $
            "Configuração em " <> T.pack caminho <> ": o campo \"banco\" está vazio."
        | isRelative (cfgBanco cfg) -> Right cfg { cfgBanco = normalise (takeDirectory caminho </> cfgBanco cfg) }
        | otherwise -> Right cfg { cfgBanco = normalise (cfgBanco cfg) }
  where
    -- O Bloco de Notas e o PowerShell 5 gravam UTF-8 com BOM, que o aeson não aceita.
    semBom bytes
      | BL.take 3 bytes == BL.pack [0xEF, 0xBB, 0xBF] = BL.drop 3 bytes
      | otherwise = bytes
