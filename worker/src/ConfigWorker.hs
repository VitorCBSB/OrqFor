{-# LANGUAGE OverloadedStrings #-}

-- | Configuração de cada máquina worker, lida de um arquivo JSON na inicialização.
--
-- Fica aqui o que varia de máquina para máquina. O que precisa ser igual no
-- worker e no orquestrador (porta, caminho do WebSocket, heartbeat) fica no
-- módulo "Configuracao" do projeto shared.
--
-- Cada worker faz um só tipo de tarefa (campo "tipo"): os de PA rodam no
-- Windows, os de IPED no Linux. As seções de um tipo não podem aparecer na
-- configuração do outro, para que um worker.json copiado de outra máquina não
-- passe despercebido.
module ConfigWorker
  ( ConfigWorker (..)
  , Funcao (..)
  , ConfigPA (..)
  , Programa (..)
  , Resolucao (..)
  , tipoDaFuncao
  , carregarConfig
  ) where

import qualified Data.Aeson as Aeson
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import System.Directory (doesDirectoryExist, doesFileExist)
import System.FilePath ((</>))

import ConfigIni (lerIni)
import ConfigJson (lerConfigJson, opcoesConfig)
import Domain.Pastas (arquivoEvidencia, pastaEntradas, pastaResultados)
import Domain.Types (TipoWorker (..), WorkerId (..), codigoTipoWorker)
import ScriptPA (AjustesScript (..), ajustarConfigIni, caminhoConfigIni)
import Util (tentar)

-- | Exemplos de arquivo (worker.json). Worker de PA, no Windows:
--
-- > {
-- >   "tipo": "pa",
-- >   "orquestrador": "10.0.0.5",
-- >   "workerId": "WIN-PA-01",
-- >   "pa": { "executavel": "C:\\Users\\PA\\Desktop\\PA_Auto\\run_ahk.bat", "argumentos": [] },
-- >   "compactador": { "executavel": "C:\\Program Files\\7-Zip\\7z.exe", "argumentos": [] },
-- >   "pastaCompartilhada": "\\\\servidor\\Compartilhado",
-- >   "resolucao": { "largura": 1920, "altura": 1080 },
-- >   "escala": 100
-- > }
--
-- Worker de IPED, no Linux:
--
-- > {
-- >   "tipo": "iped",
-- >   "orquestrador": "10.0.0.5",
-- >   "workerId": "LNX-IPED-01",
-- >   "iped": { "executavel": "/opt/iped/iped.sh", "argumentos": [] },
-- >   "compactador": { "executavel": "/usr/bin/7zz", "argumentos": [] },
-- >   "pastaCompartilhada": "/mnt/shared"
-- > }
data ConfigWorker = ConfigWorker
  { cfgOrquestrador       :: String
    -- ^ Endereço (IP ou nome) da máquina do orquestrador
  , cfgWorkerId           :: WorkerId
    -- ^ Precisa estar cadastrado e ativo na tabela workers do orquestrador, com
    -- o mesmo tipo
  , cfgFuncao             :: Funcao
  , cfgCompactador        :: Programa
    -- ^ 7-Zip de linha de comando (7z.exe ou 7zz), que compacta os resultados
    -- (IPED) e os pacotes de logs (os dois tipos)
  , cfgPastaCompartilhada :: FilePath
    -- ^ Raiz da pasta compartilhada, com as pastas Demandas e Processados
    -- (ver "Domain.Pastas")
  } deriving (Show)

-- | O que o worker processa, com o que cada tipo precisa.
data Funcao
  = ProcessaPA ConfigPA
  | ProcessaIPED Programa
    -- ^ Programa do IPED (ex.: iped.sh, ou java com "-jar" e o iped.jar nos
    -- argumentos). O worker acrescenta "-d <ufdr> -o <saída> --portable" e,
    -- se o perfil escolhido não for o padrão, "-profile <perfil>".
  deriving (Show)

data ConfigPA = ConfigPA
  { paScript    :: Programa
    -- ^ Programa que roda o script do Physical Analyzer (ex.: run_ahk.bat). O
    -- config.ini do script precisa estar na mesma pasta. Roda nessa pasta.
  , paResolucao :: Maybe Resolucao
    -- ^ Resolução de tela exigida pelo script. Com outra resolução, o worker se
    -- declara indisponível e não recebe demandas. Opcional: sem o campo, a
    -- resolução não é verificada.
  , paEscala    :: Maybe Int
    -- ^ Escala de tela exigida, em porcentagem (ex.: 100). Mesmo comportamento
    -- e mesma opcionalidade de 'paResolucao'.
  } deriving (Show)

data Programa = Programa
  { progExecutavel :: FilePath
  , progArgumentos :: [String]
    -- ^ Argumentos fixos, antes dos que o worker acrescenta
  } deriving (Show, Generic)

data Resolucao = Resolucao
  { largura :: Int
  , altura  :: Int
  } deriving (Show, Eq, Generic)

tipoDaFuncao :: Funcao -> TipoWorker
tipoDaFuncao (ProcessaPA _) = WorkerPA
tipoDaFuncao (ProcessaIPED _) = WorkerIPED

-- | O arquivo como escrito: as seções de cada tipo são opcionais aqui e
-- conferidas em 'carregarConfig'.
data ArquivoConfig = ArquivoConfig
  { acTipo               :: TipoWorker
  , acOrquestrador       :: String
  , acWorkerId           :: WorkerId
  , acPa                 :: Maybe Programa
  , acIped               :: Maybe Programa
  , acCompactador        :: Programa
  , acPastaCompartilhada :: FilePath
  , acResolucao          :: Maybe Resolucao
  , acEscala             :: Maybe Int
  } deriving (Generic)

-- | Campos do JSON: ver 'opcoesConfig' (ex.: acWorkerId -> workerId).
instance Aeson.FromJSON ArquivoConfig where
  parseJSON = Aeson.genericParseJSON (opcoesConfig "ac")

instance Aeson.FromJSON Programa where
  parseJSON = Aeson.genericParseJSON (opcoesConfig "prog")

instance Aeson.FromJSON Resolucao where
  parseJSON = Aeson.genericParseJSON (opcoesConfig "")

-- | Lê e valida o arquivo de configuração. Em caso de problema, devolve uma
-- mensagem que explica o que corrigir.
--
-- Tudo o que cada demanda vai precisar é verificado aqui: um problema que só
-- aparecesse na execução faria o worker aceitar e falhar cada demanda,
-- esvaziando a fila para ERRO.
carregarConfig :: FilePath -> IO (Either Text ConfigWorker)
carregarConfig caminho = lerConfigJson caminho >>= either (pure . Left) validar
  where
    validar ac = do
      let raiz = acPastaCompartilhada ac
          compactador = progExecutavel (acCompactador ac)
          subpastas = [ raiz </> T.unpack p | p <- [pastaEntradas, pastaResultados] ]
      compactadorExiste <- doesFileExist compactador
      subpastasExistem <- mapM doesDirectoryExist subpastas
      (problemasFuncao, mFuncao) <- validarFuncao raiz ac
      let vazios = [ campo | (campo, valor) <- [ ("orquestrador", T.pack (acOrquestrador ac))
                                                , ("workerId", unWorkerId (acWorkerId ac)) ]
                           , T.null (T.strip valor) ]
          problemas = [ "o campo \"" <> campo <> "\" está vazio" | campo <- vazios ]
                   <> problemasFuncao
                   <> [ "o executável do campo \"compactador\" não existe: " <> T.pack compactador | not compactadorExiste ]
                   <> [ "a pasta " <> T.pack p <> " não existe (o campo \"pastaCompartilhada\" precisa apontar \
                        \para a raiz da pasta compartilhada, com as pastas " <> pastaEntradas <> " e "
                        <> pastaResultados <> ")"
                      | (p, False) <- zip subpastas subpastasExistem ]
      pure $ case (problemas, mFuncao) of
        ([], Just funcao) -> Right ConfigWorker
          { cfgOrquestrador = acOrquestrador ac
          , cfgWorkerId = acWorkerId ac
          , cfgFuncao = funcao
          , cfgCompactador = acCompactador ac
          , cfgPastaCompartilhada = raiz
          }
        _ -> Left $ "Configuração em " <> T.pack caminho <> ": " <> T.intercalate "; " problemas <> "."

-- | Confere as seções do tipo do worker e recusa as do outro tipo.
validarFuncao :: FilePath -> ArquivoConfig -> IO ([Text], Maybe Funcao)
validarFuncao raiz ac = case acTipo ac of
  WorkerPA -> case acPa ac of
    Nothing -> pure (faltando "pa" <> sobrando [("iped", isJust (acIped ac))], Nothing)
    Just script -> do
      existe <- doesFileExist (progExecutavel script)
      problemasIni <- if existe then verificarConfigIni raiz script else pure []
      let resolucaoInvalida = case acResolucao ac of
            Just (Resolucao l a) -> l <= 0 || a <= 0
            Nothing -> False
          problemas = sobrando [("iped", isJust (acIped ac))]
                   <> [ "o executável do campo \"pa\" não existe: " <> T.pack (progExecutavel script) | not existe ]
                   <> problemasIni
                   <> [ "a largura e a altura do campo \"resolucao\" precisam ser maiores que zero" | resolucaoInvalida ]
                   <> [ "o campo \"escala\" precisa estar entre 100 e 500 (porcentagem)"
                      | Just e <- [acEscala ac], e < 100 || e > 500 ]
      pure (problemas, Just (ProcessaPA (ConfigPA script (acResolucao ac) (acEscala ac))))
  WorkerIPED -> do
    let doOutroTipo = sobrando [ ("pa", isJust (acPa ac)), ("resolucao", isJust (acResolucao ac))
                               , ("escala", isJust (acEscala ac)) ]
    case acIped ac of
      Nothing -> pure (faltando "iped" <> doOutroTipo, Nothing)
      Just iped -> do
        existe <- doesFileExist (progExecutavel iped)
        pure ( doOutroTipo <> [ "o executável do campo \"iped\" não existe: " <> T.pack (progExecutavel iped) | not existe ]
             , Just (ProcessaIPED iped) )
  where
    tipo = codigoTipoWorker (acTipo ac)
    faltando campo = [ "o campo \"" <> campo <> "\" é obrigatório num worker do tipo " <> tipo ]
    sobrando campos = [ "o campo \"" <> campo <> "\" não se aplica a um worker do tipo " <> tipo
                      | (campo, presente) <- campos, presente ]

-- | Confere que o config.ini do script existe e que o worker conseguirá ajustá-lo
-- para as demandas (simula o ajuste, sem gravar).
verificarConfigIni :: FilePath -> Programa -> IO [Text]
verificarConfigIni raiz script = do
  -- Valores de exemplo, só ASCII: um caminho real com acentos é conferido na
  -- execução da demanda
  let exemplo = AjustesScript
        { ajPastaResultado = raiz </> T.unpack pastaResultados </> "SP"
        , ajExtracao = raiz </> T.unpack pastaEntradas </> "demanda" </> arquivoEvidencia
        , ajExaminador = "examinador"
        }
      ini = caminhoConfigIni (progExecutavel script)
  existe <- doesFileExist ini
  if not existe
    then pure [ "o config.ini do script do Physical Analyzer não existe: " <> T.pack ini ]
    else do
      r <- tentar (lerIni ini)
      pure $ case r of
        Left e -> [ "não foi possível ler " <> T.pack ini <> ": " <> T.pack (show e) ]
        Right arquivo -> case ajustarConfigIni exemplo arquivo of
          Left e -> [ T.pack ini <> ": " <> e ]
          Right _ -> []
