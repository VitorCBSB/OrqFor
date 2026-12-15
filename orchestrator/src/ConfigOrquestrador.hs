{-# LANGUAGE OverloadedStrings #-}

-- | Configuração do orquestrador, lida de um arquivo JSON (orquestrador.json) na
-- inicialização.
--
-- Fica aqui o que varia de instalação para instalação. O que precisa ser igual
-- no worker e no orquestrador (porta, caminho do WebSocket, heartbeat) fica no
-- módulo "Configuracao" do projeto shared.
module ConfigOrquestrador
  ( ConfigOrquestrador (..)
  , obterConfig
  ) where

import qualified Data.Aeson as Aeson
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import System.Directory (doesDirectoryExist, doesFileExist)
import System.FilePath (isRelative, normalise, takeDirectory, (</>))

import ConfigJson (lerConfigJson, opcoesConfig)
import Diretorios (Diretorios (..))
import Domain.Pastas (pastaEntradas, pastaResultados)

-- | Exemplo de arquivo (orquestrador.json):
--
-- > {
-- >   "banco": "/var/lib/orquestrador-forense/orquestrador.db",
-- >   "pastaCompartilhada": "/mnt/shared"
-- > }
data ConfigOrquestrador = ConfigOrquestrador
  { cfgBanco :: FilePath
    -- ^ Arquivo SQLite. Um caminho relativo é relativo à pasta do orquestrador.json.
  , cfgPastaCompartilhada :: FilePath
    -- ^ Raiz da pasta compartilhada, com as pastas Demandas e Processados (ver
    -- "Domain.Pastas"). É nela que as evidências são procuradas no envio do
    -- formulário.
  } deriving (Show, Generic)

-- | Campos do JSON: ver 'opcoesConfig' (ex.: cfgBanco -> banco).
instance Aeson.FromJSON ConfigOrquestrador where
  parseJSON = Aeson.genericParseJSON (opcoesConfig "cfg")

-- | Lê o arquivo informado (opção @--config@) ou, sem ele, o orquestrador.json
-- da pasta de configuração. O arquivo precisa existir. Devolve também o
-- caminho lido, para o log da inicialização.
obterConfig :: Diretorios -> Maybe FilePath -> IO (Either Text (ConfigOrquestrador, FilePath))
obterConfig dirs informado = do
  let caminho = fromMaybe (dirConfiguracao dirs </> "orquestrador.json") informado
  existe <- doesFileExist caminho
  if existe
    then fmap (, caminho) <$> carregarConfig caminho
    else pure $ Left $ "Arquivo de configuração não encontrado: " <> T.pack caminho
      <> ". Crie-o a partir de orquestrador.exemplo.json (ou indique outro com a opção --config)."

-- | Lê e valida o arquivo. Em caso de problema, devolve uma mensagem que explica
-- o que corrigir.
carregarConfig :: FilePath -> IO (Either Text ConfigOrquestrador)
carregarConfig caminho = do
  lido <- lerConfigJson caminho
  case lido >>= validar of
    Left erro -> pure (Left erro)
    Right cfg -> fmap (cfg <$) (conferirPastaCompartilhada (cfgPastaCompartilhada cfg))
  where
    conferirPastaCompartilhada raiz = do
      let subpastas = [ raiz </> T.unpack p | p <- [pastaEntradas, pastaResultados] ]
      existem <- mapM doesDirectoryExist subpastas
      pure $ case [ p | (p, False) <- zip subpastas existem ] of
        [] -> Right ()
        faltando -> Left $ "Configuração em " <> T.pack caminho <> ": o campo \"pastaCompartilhada\" precisa \
          \apontar para a raiz da pasta compartilhada, mas não existe " <> T.intercalate " nem " (map T.pack faltando) <> "."
    validar cfg
      | null (cfgBanco cfg) = Left $
          "Configuração em " <> T.pack caminho <> ": o campo \"banco\" está vazio."
      | null (cfgPastaCompartilhada cfg) = Left $
          "Configuração em " <> T.pack caminho <> ": o campo \"pastaCompartilhada\" está vazio."
      | isRelative (cfgBanco cfg) = Right cfg { cfgBanco = normalise (takeDirectory caminho </> cfgBanco cfg) }
      | otherwise = Right cfg { cfgBanco = normalise (cfgBanco cfg) }
