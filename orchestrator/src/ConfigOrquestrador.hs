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
  , cfgPastaCompartilhada :: Maybe FilePath
    -- ^ Raiz da pasta compartilhada, com as pastas Demandas e Processados (ver
    -- "Domain.Pastas"). Opcional: sem ela, o caminho das demandas não é
    -- conferido no envio do formulário, só quando o worker as executa.
  } deriving (Show, Generic)

-- | De onde veio a configuração, para o log da inicialização.
data OrigemConfig
  = DoArquivo FilePath
  | PadraoSemArquivo FilePath
    -- ^ Não há arquivo no local padrão (informado); valem os valores padrão

-- | Campos do JSON: ver 'opcoesConfig' (ex.: cfgBanco -> banco).
instance Aeson.FromJSON ConfigOrquestrador where
  parseJSON = Aeson.genericParseJSON (opcoesConfig "cfg")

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
    padrao = ConfigOrquestrador { cfgBanco = dirDados dirs </> "orquestrador.db", cfgPastaCompartilhada = Nothing }

-- | Lê e valida o arquivo. Em caso de problema, devolve uma mensagem que explica
-- o que corrigir.
carregarConfig :: FilePath -> IO (Either Text ConfigOrquestrador)
carregarConfig caminho = do
  lido <- lerConfigJson caminho
  case lido >>= validar of
    Left erro -> pure (Left erro)
    Right cfg -> maybe (pure (Right cfg)) (fmap (cfg <$) . conferirPastaCompartilhada) (cfgPastaCompartilhada cfg)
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
      | isRelative (cfgBanco cfg) = Right cfg { cfgBanco = normalise (takeDirectory caminho </> cfgBanco cfg) }
      | otherwise = Right cfg { cfgBanco = normalise (cfgBanco cfg) }
