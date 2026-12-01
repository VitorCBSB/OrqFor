{-# LANGUAGE OverloadedStrings #-}

module Main where

import qualified Data.Text as T
import System.Directory (createDirectoryIfMissing)
import System.Environment (getArgs, getExecutablePath)
import System.Exit (exitFailure)
import System.FilePath (takeDirectory, (</>))
import System.IO (BufferMode (LineBuffering), hSetBuffering, hSetEncoding, stderr, stdout, utf8)

import Ambiente (atualizarSituacaoSessao, novoAmbiente)
import ConfigWorker (ConfigWorker (..), Resolucao (..), carregarConfig)
import Log (registrar)
import Sessao (manterConexao)
import ProcessosFilhos (encerrarFilhosJuntoComOWorker)
import SessaoGrafica (prepararLeituraDaTela)

main :: IO ()
main = do
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  -- Logs imediatos mesmo quando a saída é redirecionada para arquivo ou pipe
  hSetBuffering stdout LineBuffering
  -- Antes de qualquer leitura da tela (ver 'prepararLeituraDaTela')
  prepararLeituraDaTela
  -- Antes de executar qualquer programa (ver 'encerrarFilhosJuntoComOWorker')
  job <- encerrarFilhosJuntoComOWorker
  registrar "Processos" $ case job of
    Right () -> "Os programas executados pelo worker serão encerrados junto com ele."
    Left motivo -> "AVISO: os programas executados pelo worker podem continuar rodando se ele for \
                   \encerrado à força (" <> motivo <> ")."

  -- Arquivos do worker ficam ao lado do executável (o diretório de trabalho
  -- de uma tarefa agendada pode ser, por exemplo, C:\Windows\System32).
  dirExecutavel <- takeDirectory <$> getExecutablePath
  args <- getArgs
  caminhoConfig <- case args of
    []  -> pure (dirExecutavel </> "worker.json")
    [c] -> pure c
    _ -> do
      putStrLn "Uso: worker.exe [ARQUIVO_DE_CONFIGURACAO]"
      putStrLn "Sem argumento, lê worker.json na pasta do executável (ver worker.exemplo.json)."
      exitFailure

  resultado <- carregarConfig caminhoConfig
  cfg <- case resultado of
    Right cfg -> pure cfg
    Left erro -> do
      registrar "Configuração" erro
      exitFailure
  registrar "Configuração" $ "Lida de " <> T.pack caminhoConfig
    <> "; pasta das demandas: " <> T.pack (cfgPastaDemandas cfg)
    <> case cfgResolucao cfg of
         Just (Resolucao l a) -> "; resolução exigida: " <> T.pack (show l) <> "x" <> T.pack (show a)
         Nothing -> "; resolução não verificada (campo \"resolucao\" ausente)"
    <> case cfgEscala cfg of
         Just e -> "; escala exigida: " <> T.pack (show e) <> "%"
         Nothing -> "; escala não verificada (campo \"escala\" ausente)"

  let dirPendentes = dirExecutavel </> "resultados-pendentes"
      dirLogs = dirExecutavel </> "logs-execucao"
  mapM_ (createDirectoryIfMissing True) [dirPendentes, dirLogs]
  amb <- novoAmbiente cfg dirPendentes dirLogs
  -- Registra já na inicialização se a sessão permite automação, para facilitar
  -- o diagnóstico de uma instalação mesmo sem o orquestrador no ar.
  _ <- atualizarSituacaoSessao amb
  manterConexao amb
