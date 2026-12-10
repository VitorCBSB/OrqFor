{-# LANGUAGE OverloadedStrings #-}

-- | Execução dos programas externos de uma demanda (Physical Analyzer, IPED,
-- 7-Zip): saída no log da demanda, motivo da falha com as últimas linhas do
-- log e, para programas com interface gráfica, captura da tela na falha.
module Etapas.Programa
  ( OpcoesPrograma (..)
  , opcoesPadrao
  , rodar
  ) where

import qualified Control.Exception as EX
import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import qualified Data.Text.IO as TIO
import Data.Time (defaultTimeLocale, formatTime, getZonedTime)
import System.Exit (ExitCode (..))
import System.IO
import System.Process

import ArquivosDemanda (arquivoCaptura)
import Ambiente (Ambiente (..))
import CapturaTela (capturarTela)
import ConfigWorker (Programa (..))
import Domain.Types (DemandaId)
import Etapas.Contexto
import Log (exibirDemanda)
import Util (tentar)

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

-- | Roda o programa no diretório informado, com os argumentos fixos do
-- programa seguidos de 'extras'. Tem sucesso se o programa termina com o
-- código 0; com o código de recusa, a demanda volta para a fila.
rodar :: Contexto -> Text -> Programa -> FilePath -> [String] -> OpcoesPrograma -> Passo ()
rodar ctx rotulo programa diretorio extras opcoes = do
  anotar ctx (rotulo <> ": executando " <> exibirComando (opSegredos opcoes) programa extras)
  codigo <- rodarComLog rotulo programa diretorio extras (opSegredos opcoes) arquivoLog (ctxDemandaId ctx)
  case codigo of
    ExitSuccess -> do
      anotar ctx (rotulo <> ": terminou com sucesso.")
      pure (Right ())
    ExitFailure c -> do
      -- Logo que o programa termina, antes que a tela mude
      captura <- if opCapturarTela opcoes then Just <$> capturarTelaDaDemanda ctx else pure Nothing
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
  where
    arquivoLog = ctxArquivoLog ctx

-- | Grava a tela ao lado do log da demanda, para ser vista na máquina
-- (ex.: por área de trabalho remota). Devolve o arquivo ou o motivo da falha.
capturarTelaDaDemanda :: Contexto -> IO (Either Text FilePath)
capturarTelaDaDemanda ctx = do
  agora <- getZonedTime
  let arquivo = arquivoCaptura (ambDirLogs (ctxAmbiente ctx)) (ctxDemandaId ctx) agora
  r <- capturarTela arquivo
  case r of
    Right () -> do
      anotar ctx ("captura da tela em " <> T.pack arquivo)
      pure (Right arquivo)
    Left e -> do
      anotar ctx ("captura da tela falhou: " <> e)
      pure (Left e)

-- | Linha de comando para os logs, com os segredos trocados por asteriscos.
exibirComando :: [String] -> Programa -> [String] -> Text
exibirComando segredos programa extras =
  foldr (\segredo texto -> T.replace (T.pack segredo) "********" texto)
        (T.pack (unwords (progExecutavel programa : progArgumentos programa <> extras)))
        (filter (not . null) segredos)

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
