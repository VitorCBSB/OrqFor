{-# LANGUAGE OverloadedStrings #-}

module Main where

import Control.Monad (unless)
import qualified Data.Text as T
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (BufferMode (LineBuffering), hSetBuffering, hSetEncoding, stderr, stdout, utf8)

import Ambiente (atualizarSituacaoSessao, novoAmbiente)
import ConfigWorker (ConfigIPED (..), ConfigPA (..), ConfigWorker (..), Funcao (..), Resolucao (..), carregarConfig, tipoDaFuncao)
import Domain.Types (codigoTipoWorker)
import Diretorios (Componente (Worker), Diretorios (..), diretoriosDe)
import Log (registrar)
import ProcessosFilhos (encerrarFilhosJuntoComOWorker)
import Sessao (manterConexao)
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

  -- Configuração e dados no diretório padrão de cada sistema (ver "Diretorios")
  diretorios <- diretoriosDe Worker
  let configPadrao = dirConfiguracao diretorios </> "worker.json"
  args <- getArgs
  caminhoConfig <- case args of
    []  -> do
      existe <- doesFileExist configPadrao
      unless existe $ do
        registrar "Configuração" $ "Arquivo de configuração não encontrado: " <> T.pack configPadrao
          <> ". Crie-o a partir de worker.exemplo.json (PA) ou worker-iped.exemplo.json (IPED), \
          \ou indique outro caminho como argumento do worker."
        exitFailure
      pure configPadrao
    [c] -> pure c
    _ -> do
      putStrLn "Uso: worker [ARQUIVO_DE_CONFIGURACAO]"
      putStrLn $ "Sem argumento, lê " <> configPadrao <> " (ver worker.exemplo.json e worker-iped.exemplo.json)."
      exitFailure

  resultado <- carregarConfig caminhoConfig
  cfg <- case resultado of
    Right cfg -> pure cfg
    Left erro -> do
      registrar "Configuração" erro
      exitFailure
  registrar "Configuração" $ "Lida de " <> T.pack caminhoConfig
    <> "; tipo: " <> codigoTipoWorker (tipoDaFuncao (cfgFuncao cfg))
    <> "; pasta compartilhada: " <> T.pack (cfgPastaCompartilhada cfg)
    <> case cfgFuncao cfg of
         ProcessaIPED configIPED -> "; pasta de trabalho: " <> T.pack (ipedPastaTrabalho configIPED)
         ProcessaPA configPA ->
           (case paResolucao configPA of
              Just (Resolucao l a) -> "; resolução exigida: " <> T.pack (show l) <> "x" <> T.pack (show a)
              Nothing -> "; resolução não verificada (campo \"resolucao\" ausente)")
           <> (case paEscala configPA of
                 Just e -> "; escala exigida: " <> T.pack (show e) <> "%"
                 Nothing -> "; escala não verificada (campo \"escala\" ausente)")

  let dirPendentes = dirDados diretorios </> "resultados-pendentes"
      dirLogs = dirDados diretorios </> "logs-execucao"
  mapM_ (createDirectoryIfMissing True) [dirPendentes, dirLogs]
  registrar "Configuração" $ "Resultados pendentes em " <> T.pack dirPendentes
    <> "; logs das demandas em " <> T.pack dirLogs

  amb <- novoAmbiente cfg dirPendentes dirLogs
  -- Registra já na inicialização se a sessão permite automação, para facilitar
  -- o diagnóstico de uma instalação mesmo sem o orquestrador no ar.
  _ <- atualizarSituacaoSessao amb
  manterConexao amb
