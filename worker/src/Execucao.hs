{-# LANGUAGE OverloadedStrings #-}

-- | Execução de uma demanda: processamento pelo Physical Analyzer (script
-- AutoHotkey) seguido do processamento, pelo IPED, do UFDR gerado.
--
-- Cada demanda ganha uma pasta dentro de "pastaDemandas":
--
-- > demanda-<id>_<data de criação>\
-- >     2_Processados_Cellebrite\    saída do Physical Analyzer, com o .ufdr
-- >     3_Processados_IPED\          saída do IPED, com a lista de arquivos
-- >                                  (FileList.csv ou Lista de Arquivos.csv) e o .sha256 dela
-- >     Dados_Processados.7z         as duas pastas acima, compactadas com senha
-- >     Dados_Processados.7z.sha256  o hash SHA-256 do .7z
-- >     Dados_Processados_senha.txt  a senha do .7z
--
-- A saída padrão e a de erro dos programas vão para o log da demanda, em
-- 'ambDirLogs'. Cada programa tem sucesso se termina com o código 0.
module Execucao
  ( executarDemanda
  ) where

import Control.Concurrent.STM (atomically, writeTVar)
import qualified Control.Exception as EX
import Control.Monad (filterM, forM)
import qualified Data.ByteString as BS
import Data.Char (toLower)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import qualified Data.Text.IO as TIO
import Data.Time (defaultTimeLocale, formatTime, getCurrentTime, getTimeZone, getZonedTime, utcToLocalTime)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, listDirectory, removeDirectory)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, takeExtension, takeFileName, (</>))
import System.IO
import System.Process

import Ambiente
import CapturaTela (capturarTela)
import ConfigIni (gravarIni, lerIni)
import ConfigWorker (ConfigWorker (..), Programa (..))
import HashArquivo (gravarArquivoSha256)
import Domain.Protocol
import Domain.Types
import Log (exibirDemanda, registrar)
import PacoteLogs (montarPacoteLogs)
import Pendentes (gravarPendente)
import Domain.Pastas (arquivoCompactado, arquivoSenhaCompactado, subpastaProcessadosIPED, subpastaProcessadosPA)
import ScriptPA
import Senha (gerarSenha)
import Util (tentar)

executarDemanda :: Ambiente -> Demanda -> IO ()
executarDemanda amb demanda = do
  inicio <- getCurrentTime
  nome <- nomeDaPasta demanda
  let did = demandaId demanda
      cfg = ambConfig amb
      pa = cfgPa cfg
      iped = cfgIped cfg
      compactador = cfgCompactador cfg
      pasta = cfgPastaDemandas cfg </> nome
      arquivoLog = ambDirLogs amb </> ("demanda-" <> show (unDemandaId did) <> ".log")
      anotar texto = registrar "Execução" ("Demanda " <> exibirDemanda did <> ": " <> texto)

      -- Grava em disco antes de enviar, para o resultado sobreviver a uma queda
      -- de conexão (ver módulo 'Pendentes').
      reportar msg = do
        gravarPendente (ambDirPendentes amb) did msg
        enviarSePossivel amb msg

      falhar motivo = do
        anotar ("falhou: " <> motivo)
        reportar (DemandaFalhou did motivo)

      -- Problema da máquina, não da demanda: ela volta para a fila e o worker
      -- fica indisponível por um tempo (ver 'pausarPorProblemaDeAmbiente').
      recusar motivo = do
        anotar ("devolvida à fila por problema de ambiente: " <> motivo)
        removerSeVazia pasta
        pausarPorProblemaDeAmbiente amb motivo
        reportar (DemandaRecusada did motivo)

      etapa e = do
        anotar ("etapa " <> T.pack (show e))
        enviarSePossivel amb (AtualizacaoEtapa did e)

      -- Grava a tela ao lado do log da demanda, para ser vista na máquina
      -- (ex.: por área de trabalho remota). Devolve o arquivo ou o motivo da falha.
      capturarTelaDaDemanda = do
        agora <- getZonedTime
        let arquivo = ambDirLogs amb </> ("demanda-" <> show (unDemandaId did) <> "_"
                        <> formatTime defaultTimeLocale "%Y%m%d-%H%M%S" agora <> ".png")
        r <- capturarTela arquivo
        case r of
          Right () -> do
            anotar ("captura da tela em " <> T.pack arquivo)
            pure (Right arquivo)
          Left e -> do
            anotar ("captura da tela falhou: " <> e)
            pure (Left e)

      -- Hash da lista de arquivos gerada pelo IPED, para a conferência posterior
      -- da integridade do processamento.
      gravarHashListaIped saidaIped = do
        existentes <- filterM (doesFileExist . (saidaIped </>)) nomesListaIped
        case existentes of
          [] -> pure (Left ("O IPED terminou, mas não gerou a lista de arquivos em " <> T.pack saidaIped
                            <> " (procurada como " <> T.intercalate " e " (map T.pack nomesListaIped) <> ")."))
          nomeLista : _ -> gravarHash (saidaIped </> nomeLista)

      -- Grava <arquivo>.sha256 ao lado do arquivo (ver "HashArquivo").
      gravarHash arquivo = do
        r <- tentar (gravarArquivoSha256 arquivo)
        case r of
          Left e -> pure (Left ("Não foi possível gravar o hash de " <> T.pack arquivo <> ": " <> T.pack (show e)))
          Right hash -> do
            anotar ("SHA-256 de " <> T.pack arquivo <> ": " <> hash <> " (gravado em "
                    <> T.pack (takeFileName arquivo) <> ".sha256)")
            pure (Right ())

      -- Compacta as saídas do PA e do IPED num único .7z com senha. O -mhe=on
      -- criptografa também os nomes dos arquivos. A senha é gravada antes da
      -- compactação, para que nunca exista um .7z sem a senha dele.
      compactar = do
        senha <- gerarSenha
        let segredo = T.unpack senha
            opcoes = opcoesPadrao { opSegredos = [segredo] }
            caminhoCompactado = pasta </> arquivoCompactado
            caminhoSenha = pasta </> arquivoSenhaCompactado
        jaExiste <- doesFileExist caminhoCompactado
        if jaExiste
          then pure (Left (Falha ("O arquivo " <> T.pack caminhoCompactado <> " já existe e não é sobrescrito.")))
          else
            comoFalha (gravarSenha caminhoSenha senha) >>? \() ->
            rodar "7-Zip" compactador pasta
              ["a", "-t7z", "-mx=5", "-mhe=on", "-p" <> segredo, "--", arquivoCompactado, subpastaProcessadosPA, subpastaProcessadosIPED]
              opcoes >>? \() ->
            rodar "7-Zip (teste do arquivo)" compactador pasta ["t", "-p" <> segredo, "--", arquivoCompactado] opcoes >>? \() -> do
              anotar ("resultados compactados em " <> T.pack caminhoCompactado <> "; senha em " <> T.pack caminhoSenha)
              -- Etapa própria: para um .7z grande, o cálculo leva minutos
              etapa CalculandoHash
              comoFalha (gravarHash caminhoCompactado)

      rodar rotulo programa diretorio extras opcoes = do
        anotar (rotulo <> ": executando " <> exibirComando (opSegredos opcoes) programa extras)
        codigo <- rodarComLog rotulo programa diretorio extras (opSegredos opcoes) arquivoLog did
        case codigo of
          ExitSuccess -> do
            anotar (rotulo <> ": terminou com sucesso.")
            pure (Right ())
          ExitFailure c -> do
            -- Logo que o programa termina, antes que a tela mude
            captura <- if opCapturarTela opcoes then Just <$> capturarTelaDaDemanda else pure Nothing
            final <- finalDoLog arquivoLog
            let textoCaptura = case captura of
                  Nothing -> ""
                  Just (Right arquivo) -> "; captura da tela em " <> T.pack arquivo
                  Just (Left e) -> "; a captura da tela falhou: " <> e
                detalhes = " (log em " <> T.pack arquivoLog <> textoCaptura <> ")"
                  <> (if T.null final then "" else ". Últimas linhas: " <> final)
            pure $ Left $ if Just c == opCodigoRecusa opcoes
              then Recusa (rotulo <> " informou um problema de ambiente (código " <> T.pack (show c) <> ")" <> detalhes)
              else Falha (rotulo <> " terminou com o código " <> T.pack (show c) <> detalhes)

  -- O 'finally' garante a volta a Livre em qualquer saída, inclusive exceções
  -- assíncronas (ex.: killThread), para o worker nunca ficar preso em Ocupada.
  (`EX.finally` atomically (writeTVar (ambEstado amb) Livre)) $ do
    anotar ("pasta " <> T.pack pasta <> ", log em " <> T.pack arquivoLog)

    -- Exceções (ex.: config.ini bloqueado, executável removido depois da
    -- inicialização) são capturadas e viram falha.
    resultado <- tentar $
      comoFalha (prepararPasta pasta) >>? \() ->
      comoFalha (configurarScriptPA pa pasta) >>? \nomeUfdr -> do
        anotar ("config.ini ajustado: SaveTo = " <> T.pack pasta <> ", ReportSubDir = " <> T.pack subpastaProcessadosPA)
        etapa ExecutandoPA
        rodar "Physical Analyzer" pa (takeDirectory (progExecutavel pa)) []
          opcoesPadrao { opCodigoRecusa = Just codigoSaidaProblemaAmbiente, opCapturarTela = True } >>? \() ->
          comoFalha (localizarUfdr pasta nomeUfdr) >>? \ufdr -> do
            anotar ("UFDR gerado: " <> T.pack ufdr)
            etapa ExecutandoIPED
            rodar "IPED" iped pasta
              (["-d", ufdr, "-o", pasta </> subpastaProcessadosIPED, "--portable"]
                <> argumentosPerfilIped (perfilIPED (demandaConfig demanda)))
              opcoesPadrao >>? \() ->
              comoFalha (gravarHashListaIped (pasta </> subpastaProcessadosIPED)) >>? \() -> do
                etapa Compactando
                compactar

    -- Antes do resultado final: depois dele o orquestrador já pode enviar outra
    -- demanda a este worker. Um problema aqui não afeta o resultado.
    pacote <- tentar (montarPacoteLogs compactador (ambDirLogs amb) (ambDirPendentes amb) did inicio arquivoLog)
    arquivoPacote <- case pacote of
      Right (Right arquivo) -> Just arquivo <$ anotar ("logs reunidos em " <> T.pack arquivo)
      Right (Left e) -> Nothing <$ anotar ("os logs não puderam ser reunidos: " <> e)
      Left e -> Nothing <$ anotar ("os logs não puderam ser reunidos: " <> T.pack (show e))

    case resultado of
      Left e -> falhar ("Erro inesperado na execução: " <> T.pack (show e))
      Right (Left (Falha motivo)) -> falhar motivo
      Right (Left (Recusa motivo)) -> recusar motivo
      Right (Right ()) -> do
        anotar "processamento concluído."
        -- Relativo à pasta de demandas: o orquestrador o resolve com a raiz dele
        reportar (DemandaConcluida did (CaminhoCompartilhado (T.pack nome)))

    mapM_ (enviarLogsSePossivel amb did) arquivoPacote

-- | Perfil de processamento do IPED escolhido no formulário. O perfil padrão
-- é o que o IPED usa quando nenhum é informado.
argumentosPerfilIped :: IPEDProfile -> [String]
argumentosPerfilIped perfil = case perfil of
  IPEDDefault -> []
  Blind -> ["-profile", "blind"]
  Fastmode -> ["-profile", "fastmode"]
  Forensic -> ["-profile", "forensic"]
  Pedo -> ["-profile", "pedo"]
  Triage -> ["-profile", "triage"]

-- | Nomes da lista de arquivos que o IPED grava na pasta de saída, conforme o
-- idioma em que ele roda. Vale o primeiro que existir.
nomesListaIped :: [FilePath]
nomesListaIped = ["FileList.csv", "Lista de Arquivos.csv"]

-- | Como 'rodar' trata um programa.
data OpcoesPrograma = OpcoesPrograma
  { opCodigoRecusa :: Maybe Int
    -- ^ Código de saída que indica problema de ambiente, se o programa tiver um
  , opCapturarTela :: Bool
    -- ^ Se a tela é capturada quando o programa falha (só faz sentido para
    -- programas com interface gráfica)
  , opSegredos     :: [String]
    -- ^ Textos dos argumentos que não podem aparecer nos logs (ex.: a senha do 7-Zip)
  }

opcoesPadrao :: OpcoesPrograma
opcoesPadrao = OpcoesPrograma { opCodigoRecusa = Nothing, opCapturarTela = False, opSegredos = [] }

-- | Linha de comando para os logs, com os segredos trocados por asteriscos.
exibirComando :: [String] -> Programa -> [String] -> Text
exibirComando segredos programa extras =
  foldr (\segredo texto -> T.replace (T.pack segredo) "********" texto)
        (T.pack (unwords (progExecutavel programa : progArgumentos programa <> extras)))
        (filter (not . null) segredos)

-- | Grava a senha sozinha no arquivo, sem quebra de linha, para que ela possa
-- ser copiada inteira sem levar caracteres a mais.
gravarSenha :: FilePath -> Text -> IO (Either Text ())
gravarSenha arquivo senha = do
  r <- tentar (BS.writeFile arquivo (TE.encodeUtf8 senha))
  pure $ case r of
    Left e -> Left ("Não foi possível gravar a senha em " <> T.pack arquivo <> ": " <> T.pack (show e))
    Right () -> Right ()

-- | Por que a execução parou antes do fim.
data Desfecho
  = Falha Text   -- ^ a demanda falhou: vai para ERRO
  | Recusa Text  -- ^ problema da máquina: a demanda volta para a fila

comoFalha :: IO (Either Text a) -> IO (Either Desfecho a)
comoFalha = fmap (either (Left . Falha) Right)

-- | Remove a pasta da demanda se ela estiver vazia, para que a próxima
-- tentativa (talvez em outro worker) não a encontre já existente.
removerSeVazia :: FilePath -> IO ()
removerSeVazia pasta = do
  r <- tentar $ do
    existe <- doesDirectoryExist pasta
    vazia <- if existe then null <$> listDirectory pasta else pure False
    if vazia then removeDirectory pasta else pure ()
  case r of
    Left e -> registrar "Execução" ("não foi possível remover a pasta vazia " <> T.pack pasta <> ": " <> T.pack (show e))
    Right () -> pure ()

-- | Encadeia passos que podem falhar com um motivo: o segundo só roda se o
-- primeiro tiver sucesso.
(>>?) :: IO (Either e a) -> (a -> IO (Either e b)) -> IO (Either e b)
m >>? f = m >>= either (pure . Left) f
infixr 1 >>?

-- | Ex.: demanda-12_20261130-101500, com a data de criação no horário local. A
-- data torna o nome único mesmo se os ids recomeçarem (banco recriado), e é
-- sempre a mesma para a demanda.
nomeDaPasta :: Demanda -> IO FilePath
nomeDaPasta demanda = do
  let criada = demandaCriadaEm demanda
  fuso <- getTimeZone criada
  pure $ "demanda-" <> show (unDemandaId (demandaId demanda))
    <> "_" <> formatTime defaultTimeLocale "%Y%m%d-%H%M%S" (utcToLocalTime fuso criada)

-- | Cria a pasta da demanda. Uma pasta que já tenha conteúdo não é usada, para
-- nunca gravar por cima de um processamento anterior.
prepararPasta :: FilePath -> IO (Either Text ())
prepararPasta pasta = do
  existe <- doesDirectoryExist pasta
  conteudo <- if existe then listDirectory pasta else [] <$ createDirectoryIfMissing True pasta
  pure $ if null conteudo
    then Right ()
    else Left ("a pasta da demanda já existe e não está vazia: " <> T.pack pasta)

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

-- | Roda o programa com as saídas padrão e de erro gravadas no fim do log da
-- demanda. A entrada padrão é fechada: um "pause" num .bat não trava a execução.
rodarComLog :: Text -> Programa -> FilePath -> [String] -> [String] -> FilePath -> DemandaId -> IO ExitCode
rodarComLog rotulo programa diretorio extras segredos arquivoLog did = do
  let executavel = progExecutavel programa
      argumentos = progArgumentos programa <> extras
  agora <- getZonedTime
  h <- openFile arquivoLog AppendMode
  hSetEncoding h utf8
  TIO.hPutStrLn h $ "=== Demanda " <> exibirDemanda did <> " | " <> rotulo <> " iniciado em "
    <> T.pack (formatTime defaultTimeLocale "%Y-%m-%d %H:%M:%S" agora)
    <> " | " <> exibirComando segredos programa extras
  hFlush h
  let processo = (proc executavel argumentos)
        { cwd = Just diretorio
        , std_in = CreatePipe
        , std_out = UseHandle h
        , std_err = UseHandle h
        }
  -- 'withCreateProcess' fecha o handle do log e garante que o processo não
  -- fica órfão se esta thread for interrompida.
  (withCreateProcess processo $ \mEntrada _ _ ph -> do
      mapM_ hClose mEntrada
      waitForProcess ph)
    `EX.onException` hClose h

-- | Últimas linhas do log, para incluir no motivo de uma falha. Só o fim do
-- arquivo é lido (o log do IPED pode ser grande). A saída dos programas costuma
-- vir na página de código do console, não em UTF-8; bytes inválidos são
-- substituídos em vez de causar erro.
finalDoLog :: FilePath -> IO Text
finalDoLog arquivoLog = do
  r <- tentar $ withBinaryFile arquivoLog ReadMode $ \h -> do
    tamanho <- hFileSize h
    let lidos = min tamanho 16384
    hSeek h AbsoluteSeek (tamanho - lidos)
    BS.hGet h (fromIntegral lidos)
  pure $ case r of
    Left _ -> ""
    Right bytes ->
      -- Sem as linhas de cabeçalho que o próprio worker escreve no log
      let linhas = filter (\l -> not (T.null l) && not ("=== Demanda" `T.isPrefixOf` l))
                 . map T.strip . T.lines
                 $ TE.decodeUtf8With TEE.lenientDecode bytes
          ultimas = T.intercalate " | " (drop (length linhas - 5) linhas)
      in if T.length ultimas > 600 then "..." <> T.takeEnd 600 ultimas else ultimas
