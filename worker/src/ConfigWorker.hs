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
  , ConfigIPED (..)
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
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist)
import System.FilePath (isAbsolute, (</>))

import ConfigIni (lerIni)
import ConfigJson (lerConfigJson, opcoesConfig)
import Domain.Pastas (pastaEntradas, pastaResultados)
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
-- >   "pastaTrabalho": "C:\\OrqFor\\trabalho",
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
-- >   "iped": { "executavel": "/home/iped/.nix-profile/bin/iped", "argumentos": ["--nogui"] },
-- >   "compactador": { "executavel": "/usr/bin/7zz", "argumentos": [] },
-- >   "pastaTrabalho": "/var/tmp/orquestrador-forense",
-- >   "pastaCompartilhada": "/mnt/shared"
-- > }
data ConfigWorker = ConfigWorker
  { cfgOrquestrador       :: String
    -- ^ Endereço (IP ou nome) da máquina do orquestrador
  , cfgWorkerId           :: WorkerId
    -- ^ Precisa estar cadastrado e ativo na tabela workers do orquestrador, com
    -- o mesmo tipo
  , cfgFuncao             :: Funcao
  , cfgPastaCompartilhada :: FilePath
    -- ^ Raiz da pasta compartilhada, com as pastas Demandas e Processados
    -- (ver "Domain.Pastas")
  , cfgPastaTrabalho      :: FilePath
    -- ^ Pasta local (num disco da própria máquina, e não na pasta compartilhada)
    -- em que o programa da etapa grava a saída (o relatório do PA; a saída do
    -- IPED e o .7z). Os programas escrevem muitos arquivos, o que é lento numa
    -- pasta de rede; a pasta compartilhada recebe os resultados prontos, no fim
    -- (ver "Etapas.Envio"). Cada demanda usa uma subpasta, que o worker apaga
    -- depois do envio e mantém se a demanda falhar. Caminho absoluto.
  } deriving (Show)

-- | O que o worker processa, com o que cada tipo precisa.
data Funcao
  = ProcessaPA ConfigPA
  | ProcessaIPED ConfigIPED
  deriving (Show)

data ConfigIPED = ConfigIPED
  { ipedPrograma    :: Programa
    -- ^ Programa do IPED (ex.: o iped do pacote Nix, ou java com "-jar" e o
    -- iped.jar nos argumentos). O worker acrescenta "-d <ufdr> -o <saída>
    -- --portable -log <log do IPED>" e, se o perfil escolhido não for o
    -- padrão, "-profile <perfil>".
  , ipedCompactador :: Programa
    -- ^ 7-Zip de linha de comando (7zz ou 7z.exe), que compacta os resultados
    -- num .7z com senha
  } deriving (Show)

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
  , acCompactador        :: Maybe Programa
  , acPastaTrabalho      :: Maybe FilePath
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
          subpastas = [ raiz </> T.unpack p | p <- [pastaEntradas, pastaResultados] ]
      subpastasExistem <- mapM doesDirectoryExist subpastas
      (problemasFuncao, mFuncao) <- validarFuncao raiz ac
      problemasTrabalho <- validarPastaTrabalho (acPastaTrabalho ac)
      let vazios = [ campo | (campo, valor) <- [ ("orquestrador", T.pack (acOrquestrador ac))
                                                , ("workerId", unWorkerId (acWorkerId ac)) ]
                           , T.null (T.strip valor) ]
          problemas = [ "o campo \"" <> campo <> "\" está vazio" | campo <- vazios ]
                   <> problemasFuncao
                   <> problemasTrabalho
                   <> [ "a pasta " <> T.pack p <> " não existe (o campo \"pastaCompartilhada\" precisa apontar \
                        \para a raiz da pasta compartilhada, com as pastas " <> pastaEntradas <> " e "
                        <> pastaResultados <> ")"
                      | (p, False) <- zip subpastas subpastasExistem ]
      pure $ case (problemas, mFuncao, acPastaTrabalho ac) of
        ([], Just funcao, Just trabalho) -> Right ConfigWorker
          { cfgOrquestrador = acOrquestrador ac
          , cfgWorkerId = acWorkerId ac
          , cfgFuncao = funcao
          , cfgPastaCompartilhada = raiz
          , cfgPastaTrabalho = trabalho
          }
        _ -> Left $ "Configuração em " <> T.pack caminho <> ": " <> T.intercalate "; " problemas <> "."

-- | Confere as seções do tipo do worker e recusa as do outro tipo.
validarFuncao :: FilePath -> ArquivoConfig -> IO ([Text], Maybe Funcao)
validarFuncao raiz ac = case acTipo ac of
  WorkerPA -> case acPa ac of
    Nothing -> pure (faltando "pa" <> doOutroTipo, Nothing)
    Just script -> do
      existe <- doesFileExist (progExecutavel script)
      problemasIni <- if existe then verificarConfigIni raiz script else pure []
      let resolucaoInvalida = case acResolucao ac of
            Just (Resolucao l a) -> l <= 0 || a <= 0
            Nothing -> False
          problemas = doOutroTipo
                   <> [ "o executável do campo \"pa\" não existe: " <> T.pack (progExecutavel script) | not existe ]
                   <> problemasIni
                   <> [ "a largura e a altura do campo \"resolucao\" precisam ser maiores que zero" | resolucaoInvalida ]
                   <> [ "o campo \"escala\" precisa estar entre 100 e 500 (porcentagem)"
                      | Just e <- [acEscala ac], e < 100 || e > 500 ]
      pure (problemas, Just (ProcessaPA (ConfigPA script (acResolucao ac) (acEscala ac))))
    where
      doOutroTipo = sobrando [("iped", isJust (acIped ac)), ("compactador", isJust (acCompactador ac))]
  WorkerIPED -> case (acIped ac, acCompactador ac) of
    (Just iped, Just compactador) -> do
      problemas <- concat <$> mapM programaInexistente [("iped", iped), ("compactador", compactador)]
      pure (doOutroTipo <> problemas, Just (ProcessaIPED (ConfigIPED iped compactador)))
    (mIped, mCompactador) -> pure
      ( concat [ faltando campo | (campo, False) <- [("iped", isJust mIped), ("compactador", isJust mCompactador)] ]
          <> doOutroTipo
      , Nothing )
    where
      doOutroTipo = sobrando [ ("pa", isJust (acPa ac)), ("resolucao", isJust (acResolucao ac))
                             , ("escala", isJust (acEscala ac)) ]
  where
    programaInexistente (campo, programa) = do
      existe <- doesFileExist (progExecutavel programa)
      pure [ "o executável do campo \"" <> campo <> "\" não existe: " <> T.pack (progExecutavel programa) | not existe ]
    tipo = codigoTipoWorker (acTipo ac)
    faltando campo = [ "o campo \"" <> campo <> "\" é obrigatório num worker do tipo " <> tipo ]
    sobrando campos = [ "o campo \"" <> campo <> "\" não se aplica a um worker do tipo " <> tipo
                      | (campo, presente) <- campos, presente ]

-- | A pasta de trabalho é obrigatória, precisa ser um caminho absoluto e poder
-- ser criada por este usuário.
validarPastaTrabalho :: Maybe FilePath -> IO [Text]
validarPastaTrabalho Nothing = pure [ "o campo \"pastaTrabalho\" é obrigatório" ]
validarPastaTrabalho (Just trabalho)
  | not (isAbsolute trabalho) =
      pure [ "o campo \"pastaTrabalho\" precisa ser um caminho absoluto: " <> T.pack trabalho ]
  | otherwise = do
      criada <- tentar (createDirectoryIfMissing True trabalho)
      pure [ "não foi possível criar a pasta " <> T.pack trabalho <> " (campo \"pastaTrabalho\"): " <> T.pack (show e)
           | Left e <- [criada] ]

-- | Confere que o config.ini do script existe e que o worker conseguirá ajustá-lo
-- para as demandas (simula o ajuste, sem gravar).
verificarConfigIni :: FilePath -> Programa -> IO [Text]
verificarConfigIni raiz script = do
  -- Valores de exemplo, só ASCII: um caminho real com acentos é conferido na
  -- execução da demanda
  let exemplo = AjustesScript
        { ajPastaResultado = raiz </> T.unpack pastaResultados </> "SP"
        , ajExtracao = raiz </> T.unpack pastaEntradas </> "demanda" </> "EvidenceCollection.ufdx"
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
