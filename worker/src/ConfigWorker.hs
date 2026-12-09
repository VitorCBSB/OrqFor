{-# LANGUAGE OverloadedStrings #-}

-- | Configuração de cada máquina worker, lida de um arquivo JSON na inicialização.
--
-- Fica aqui o que varia de máquina para máquina. O que precisa ser igual no
-- worker e no orquestrador (porta, caminho do WebSocket, heartbeat) fica no
-- módulo "Configuracao" do projeto shared.
module ConfigWorker
  ( ConfigWorker (..)
  , Programa (..)
  , Resolucao (..)
  , carregarConfig
  ) where

import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy as BL
import Data.Char (toLower)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import System.Directory (doesDirectoryExist, doesFileExist)
import System.FilePath ((</>))

import ConfigIni (lerIni)
import Domain.Types (WorkerId (..))
import ScriptPA (ajustarConfigIni, caminhoConfigIni)
import Util (tentar)

-- | Exemplo de arquivo (worker.json):
--
-- > {
-- >   "orquestrador": "10.0.0.5",
-- >   "workerId": "WIN-WORKER-01",
-- >   "pa":   { "executavel": "C:\\Users\\PA\\Desktop\\PA_Auto\\run_ahk.bat", "argumentos": [] },
-- >   "iped": { "executavel": "C:\\IPED\\iped.exe", "argumentos": [] },
-- >   "compactador": { "executavel": "C:\\Program Files\\7-Zip\\7z.exe", "argumentos": [] },
-- >   "pastaDemandas": "D:\\Demandas",
-- >   "resolucao": { "largura": 1920, "altura": 1080 },
-- >   "escala": 100
-- > }
data ConfigWorker = ConfigWorker
  { cfgOrquestrador  :: String
    -- ^ Endereço (IP ou nome) da máquina do orquestrador
  , cfgWorkerId      :: WorkerId
    -- ^ Precisa estar cadastrado e ativo na tabela workers do orquestrador
  , cfgPa            :: Programa
    -- ^ Programa que roda o script do Physical Analyzer (ex.: run_ahk.bat). O
    -- config.ini do script precisa estar na mesma pasta. Roda nessa pasta.
  , cfgIped          :: Programa
    -- ^ Programa do IPED (ex.: iped.exe, ou java com "-jar" e o iped.jar nos
    -- argumentos). O worker acrescenta "-d <ufdr> -o <saída> --portable" e,
    -- se o perfil escolhido não for o padrão, "-profile <perfil>".
  , cfgCompactador   :: Programa
    -- ^ 7-Zip de linha de comando (7z.exe), que compacta os resultados
  , cfgPastaDemandas :: FilePath
    -- ^ Pasta em que cada demanda ganha uma subpasta com os resultados
  , cfgResolucao     :: Maybe Resolucao
    -- ^ Resolução de tela exigida pelo script. Com outra resolução, o worker se
    -- declara indisponível e não recebe demandas. Opcional: sem o campo, a
    -- resolução não é verificada.
  , cfgEscala        :: Maybe Int
    -- ^ Escala de tela exigida, em porcentagem (ex.: 100). Mesmo comportamento
    -- e mesma opcionalidade de 'cfgResolucao'.
  } deriving (Show, Generic)

data Programa = Programa
  { progExecutavel :: FilePath
  , progArgumentos :: [String]
    -- ^ Argumentos fixos, antes dos que o worker acrescenta
  } deriving (Show, Generic)

data Resolucao = Resolucao
  { largura :: Int
  , altura  :: Int
  } deriving (Show, Eq, Generic)

-- | Campos do JSON: nome do campo sem o prefixo (ex.: cfgWorkerId -> workerId).
-- Campos desconhecidos são recusados, para que um erro de digitação não passe
-- despercebido.
opcoesJson :: String -> Aeson.Options
opcoesJson prefixo = Aeson.defaultOptions
  { Aeson.fieldLabelModifier = minusculaInicial . drop (length prefixo)
  , Aeson.rejectUnknownFields = True
  }
  where
    minusculaInicial (c : cs) = toLower c : cs
    minusculaInicial [] = []

instance Aeson.FromJSON ConfigWorker where
  parseJSON = Aeson.genericParseJSON (opcoesJson "cfg")

instance Aeson.FromJSON Programa where
  parseJSON = Aeson.genericParseJSON (opcoesJson "prog")

instance Aeson.FromJSON Resolucao where
  parseJSON = Aeson.genericParseJSON (opcoesJson "")

-- | Lê e valida o arquivo de configuração. Em caso de problema, devolve uma
-- mensagem que explica o que corrigir.
--
-- Tudo o que cada demanda vai precisar é verificado aqui: um problema que só
-- aparecesse na execução faria o worker aceitar e falhar cada demanda,
-- esvaziando a fila para ERRO.
carregarConfig :: FilePath -> IO (Either Text ConfigWorker)
carregarConfig caminho = do
  conteudo <- tentar (BL.readFile caminho)
  case conteudo of
    Left e -> pure $ Left $
      "Não foi possível ler o arquivo de configuração " <> T.pack caminho <> ": " <> T.pack (show e)
    Right bytes -> case Aeson.eitherDecode (semBom bytes) of
      Left erro -> pure $ Left $
        "Arquivo de configuração " <> T.pack caminho <> " inválido: " <> T.pack erro
      Right cfg -> validar cfg
  where
    -- O Bloco de Notas e o PowerShell 5 gravam UTF-8 com BOM, que o aeson não aceita.
    semBom bytes
      | BL.take 3 bytes == BL.pack [0xEF, 0xBB, 0xBF] = BL.drop 3 bytes
      | otherwise = bytes

    validar cfg = do
      let pa = progExecutavel (cfgPa cfg)
          iped = progExecutavel (cfgIped cfg)
          compactador = progExecutavel (cfgCompactador cfg)
      paExiste <- doesFileExist pa
      ipedExiste <- doesFileExist iped
      compactadorExiste <- doesFileExist compactador
      pastaExiste <- doesDirectoryExist (cfgPastaDemandas cfg)
      problemasIni <- if paExiste then verificarConfigIni cfg else pure []
      let vazios = [ campo | (campo, valor) <- [ ("orquestrador", T.pack (cfgOrquestrador cfg))
                                                , ("workerId", unWorkerId (cfgWorkerId cfg)) ]
                           , T.null (T.strip valor) ]
          resolucaoInvalida = case cfgResolucao cfg of
            Just (Resolucao l a) | l <= 0 || a <= 0 -> True
            _ -> False
          problemas = [ "o campo \"" <> campo <> "\" está vazio" | campo <- vazios ]
                   <> [ "o executável do campo \"pa\" não existe: " <> T.pack pa | not paExiste ]
                   <> [ "o executável do campo \"iped\" não existe: " <> T.pack iped | not ipedExiste ]
                   <> [ "o executável do campo \"compactador\" não existe: " <> T.pack compactador | not compactadorExiste ]
                   <> [ "a pasta do campo \"pastaDemandas\" não existe: " <> T.pack (cfgPastaDemandas cfg)
                      | not pastaExiste ]
                   <> problemasIni
                   <> [ "a largura e a altura do campo \"resolucao\" precisam ser maiores que zero"
                      | resolucaoInvalida ]
                   <> [ "o campo \"escala\" precisa estar entre 100 e 500 (porcentagem)"
                      | Just e <- [cfgEscala cfg], e < 100 || e > 500 ]
      pure $ if null problemas
        then Right cfg
        else Left $ "Configuração em " <> T.pack caminho <> ": " <> T.intercalate "; " problemas <> "."

-- | Confere que o config.ini do script existe e que o worker conseguirá ajustá-lo
-- para as demandas (simula o ajuste, sem gravar).
verificarConfigIni :: ConfigWorker -> IO [Text]
verificarConfigIni cfg = do
  let ini = caminhoConfigIni (progExecutavel (cfgPa cfg))
  existe <- doesFileExist ini
  if not existe
    then pure [ "o config.ini do script do Physical Analyzer não existe: " <> T.pack ini ]
    else do
      r <- tentar (lerIni ini)
      pure $ case r of
        Left e -> [ "não foi possível ler " <> T.pack ini <> ": " <> T.pack (show e) ]
        Right arquivo -> case ajustarConfigIni (cfgPastaDemandas cfg </> "demanda") arquivo of
          Left e -> [ T.pack ini <> ": " <> e ]
          Right _ -> []
