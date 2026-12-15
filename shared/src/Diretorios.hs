{-# LANGUAGE CPP #-}

-- | Onde cada componente guarda a configuração e os dados, seguindo o padrão
-- de cada sistema operacional.
--
-- Linux (orquestrador e worker de IPED), em ordem de prioridade:
--
-- * rodando como serviço do systemd com @ConfigurationDirectory=@ e
--   @StateDirectory=@ na unidade: os diretórios que o systemd informa nas
--   variáveis @CONFIGURATION_DIRECTORY@ e @STATE_DIRECTORY@ (normalmente
--   @\/etc\/orquestrador-forense@ e @\/var\/lib\/orquestrador-forense@);
-- * rodando como usuário: o padrão XDG, @$XDG_CONFIG_HOME\/orquestrador-forense@
--   e @$XDG_DATA_HOME\/orquestrador-forense@ (normalmente @~\/.config\/...@ e
--   @~\/.local\/share\/...@).
--
-- O worker usa o nome @orquestrador-forense-worker@ no lugar de
-- @orquestrador-forense@, para os dois poderem rodar na mesma máquina.
--
-- Windows (worker de PA): @%LOCALAPPDATA%\\OrquestradorForense\\<componente>@ para as
-- duas coisas. É a pasta local, e não a que acompanha o usuário entre máquinas
-- (%APPDATA%): a configuração e os logs são próprios de cada máquina.
module Diretorios
  ( Componente (..)
  , Diretorios (..)
  , diretoriosDe
  ) where

import System.Environment (lookupEnv)
#if defined(mingw32_HOST_OS)
import System.Directory (XdgDirectory (XdgCache), getXdgDirectory)
import System.FilePath ((</>))
#else
import System.Directory (XdgDirectory (XdgConfig, XdgData), getXdgDirectory)
#endif

data Componente = Orquestrador | Worker
  deriving (Show, Eq)

data Diretorios = Diretorios
  { dirConfiguracao :: FilePath
  , dirDados        :: FilePath
  } deriving (Show, Eq)

-- | Os diretórios não são criados aqui; quem grava neles os cria.
diretoriosDe :: Componente -> IO Diretorios

#if defined(mingw32_HOST_OS)

diretoriosDe componente = do
  local <- lookupEnv "LOCALAPPDATA"
  -- No Windows, o XdgCache do pacote directory é o próprio %LOCALAPPDATA%
  base <- maybe (getXdgDirectory XdgCache "") pure (local >>= naoVazio)
  let dir = base </> "OrquestradorForense" </> nome componente
  pure (Diretorios dir dir)
  where
    nome Orquestrador = "Orquestrador"
    nome Worker = "Worker"

#else

diretoriosDe componente = do
  configuracao <- doSystemdOu "CONFIGURATION_DIRECTORY" (getXdgDirectory XdgConfig nomeApp)
  dados <- doSystemdOu "STATE_DIRECTORY" (getXdgDirectory XdgData nomeApp)
  pure (Diretorios configuracao dados)
  where
    nomeApp = case componente of
      Orquestrador -> "orquestrador-forense"
      Worker -> "orquestrador-forense-worker"
    -- O systemd pode informar vários diretórios separados por ":"; vale o primeiro
    doSystemdOu variavel padrao = do
      valor <- lookupEnv variavel
      case takeWhile (/= ':') <$> (valor >>= naoVazio) of
        Just dir | not (null dir) -> pure dir
        _ -> padrao

#endif

naoVazio :: String -> Maybe String
naoVazio s = if null s then Nothing else Just s
