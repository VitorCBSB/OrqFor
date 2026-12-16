{-# LANGUAGE OverloadedStrings #-}

-- | Execução da parte de uma demanda que cabe a este worker, conforme o tipo
-- dele (ver "ConfigWorker"):
--
-- * PA: processa a extração (.ufdx) pelo Physical Analyzer (script AutoHotkey)
--   e informa onde ficou o UFDR ('PAConcluido'); a demanda passa para a fila
--   do IPED.
-- * IPED: processa pelo IPED o UFDR, ou a imagem .E01 (que não passa pelo PA),
--   compacta os resultados e informa o fim da demanda ('DemandaConcluida').
--
-- Cada etapa fica num módulo de "Etapas"; aqui ficam a sequência delas e o que
-- acontece ao fim.
--
-- Tudo é feito na pasta compartilhada (ver "Domain.Pastas"): a evidência é lida
-- de Demandas\<caminho> e os resultados vão para
-- Processados\SP_<ano>_<número>\<o mesmo caminho>, uma pasta que precisa estar
-- vazia quando a primeira etapa (o PA, ou o IPED numa imagem .E01) começa.
--
-- A saída padrão e a de erro dos programas vão para o log da demanda, em
-- 'ambDirLogs' (ver "Etapas.Programa").
module Execucao
  ( executarDemanda
  ) where

import Control.Concurrent.STM (atomically, writeTVar)
import qualified Control.Exception as EX
import Control.Monad (forM_, when)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (defaultTimeLocale, formatTime, getCurrentTime, getZonedTime)
import System.Directory
  ( createDirectoryIfMissing, doesDirectoryExist, doesFileExist, doesPathExist, listDirectory, removeDirectory
  , removeDirectoryRecursive, renameDirectory )
import System.FilePath (makeRelative, (</>))

import Ambiente
import ArquivosDemanda (arquivoLogDemanda)
import ConfigWorker (ConfigIPED (..), ConfigPA (..), ConfigWorker (..), Funcao (..), tipoDaFuncao)
import Domain.Pastas
  ( TipoEvidencia (..), caminhoCompartilhadoDe, caminhoDaPastaDeFalha, caminhoDoResultado, caminhoLocal
  , subpastaProcessadosIPED
  , tipoDaEntrada )
import Domain.Protocol
import Domain.Types
import Etapas.Compactacao (compactarResultados)
import Etapas.Contexto
import Etapas.Envio (enviarResultados)
import Etapas.IPED (executarIPED)
import Etapas.PA (executarPA)
import Log (registrar)
import PacoteLogs (montarPacoteLogs)
import Pendentes (gravarPendente)
import Util (tentar)

executarDemanda :: Ambiente -> Demanda -> IO ()
executarDemanda amb demanda = do
  inicio <- getCurrentTime
  let did = demandaId demanda
      cfg = ambConfig amb
      raiz = cfgPastaCompartilhada cfg
      tipo = tipoDaFuncao (cfgFuncao cfg)
      resultado = caminhoDoResultado (demandaSP demanda) (demandaEntrada demanda)
      ctx = Contexto
        { ctxAmbiente = amb
        , ctxDemanda = demanda
        , ctxPasta = caminhoLocal raiz resultado
        , ctxArquivoLog = arquivoLogDemanda (ambDirLogs amb) did
        }
      pasta = ctxPasta ctx

      -- Grava em disco antes de enviar, para o resultado sobreviver a uma queda
      -- de conexão (ver módulo 'Pendentes').
      reportar msg = do
        gravarPendente (ambDirPendentes amb) did msg
        enviarSePossivel amb msg

      falhar motivo = do
        anotar ctx ("falhou: " <> motivo)
        reportar (DemandaFalhou did motivo)

      -- Problema da máquina, não da demanda: ela volta para a fila e o worker
      -- fica indisponível por um tempo (ver 'pausarPorProblemaDeAmbiente').
      recusar motivo = do
        anotar ctx ("devolvida à fila por problema de ambiente: " <> motivo)
        removerSeVazia pasta
        pausarPorProblemaDeAmbiente amb motivo
        reportar (DemandaRecusada did motivo)

  -- O 'finally' garante a volta a Livre em qualquer saída, inclusive exceções
  -- assíncronas (ex.: killThread), para o worker nunca ficar preso em Ocupada.
  (`EX.finally` atomically (writeTVar (ambEstado amb) Livre)) $ do
    anotar ctx ("etapa de " <> codigoTipoWorker tipo <> "; resultados em " <> T.pack pasta
                <> ", log em " <> T.pack (ctxArquivoLog ctx))

    -- Exceções (ex.: config.ini bloqueado, executável removido depois da
    -- inicialização) são capturadas e viram falha.
    desfecho <- tentar $ case cfgFuncao cfg of
      ProcessaPA configPA -> etapaPA ctx raiz configPA
      ProcessaIPED configIPED -> etapaIPED ctx raiz configIPED resultado

    -- Antes do resultado: depois dele o orquestrador já pode enviar outra
    -- demanda a este worker. Um problema aqui não afeta o resultado.
    pacote <- tentar (montarPacoteLogs tipo (ambDirLogs amb) (ambDirPendentes amb) did inicio (ctxArquivoLog ctx))
    arquivoPacote <- case pacote of
      Right (Right arquivo) -> Just arquivo <$ anotar ctx ("logs reunidos em " <> T.pack arquivo)
      Right (Left e) -> Nothing <$ anotar ctx ("os logs não puderam ser reunidos: " <> e)
      Left e -> Nothing <$ anotar ctx ("os logs não puderam ser reunidos: " <> T.pack (show e))

    case desfecho of
      Left e -> falhar ("Erro inesperado na execução: " <> T.pack (show e))
      Right (Left (Falha motivo)) -> falhar motivo
      Right (Left (Recusa motivo)) -> recusar motivo
      Right (Right msg) -> do
        anotar ctx $ case msg of
          PAConcluido {} -> "PA concluído; a demanda segue para a fila do IPED."
          _ -> "processamento concluído."
        reportar msg

    mapM_ (enviarLogsSePossivel amb did) arquivoPacote

-- | Etapa do PA: processa a extração e devolve a mensagem com o UFDR gerado,
-- como caminho da pasta compartilhada.
etapaPA :: Contexto -> FilePath -> ConfigPA -> Passo MsgDoWorker
etapaPA ctx raiz configPA
  | tipoDaEntrada entrada /= Just ExtracaoCellebrite =
      pure (Left (Falha ("A demanda chegou ao PA sem uma extração .ufdx: " <> unCaminho entrada <> ".")))
  | otherwise = do
      trabalho <- novaPastaDeTrabalho ctx
      resultado <-
        -- Antes de criar qualquer coisa, para não deixar uma pasta de resultados
        -- vazia por causa de um caminho errado
        comoFalha (verificarEntrada evidencia) >>? \() ->
        comoFalha (prepararPasta ctx (pastaDeFalha ctx raiz)) >>? \() ->
        comoFalha (criarPastaTrabalho ctx trabalho) >>? \() ->
        executarPA ctx (paScript configPA) trabalho evidencia >>? \ufdrLocal ->
        enviarResultados ctx trabalho >>? \() -> do
          removerPastaDeTrabalho ctx trabalho
          -- O UFDR agora está na pasta de resultados, na pasta compartilhada
          let ufdr = ctxPasta ctx </> makeRelative trabalho ufdrLocal
          pure $ case caminhoCompartilhadoDe raiz ufdr of
            Just relativo -> Right (PAConcluido (ctxDemandaId ctx) relativo)
            Nothing -> Left (Falha ("O UFDR foi gerado fora da pasta compartilhada: " <> T.pack ufdr <> "."))
      -- Uma recusa devolve a demanda à fila: a pasta de trabalho, vazia, não deve sobrar
      case resultado of
        Left (Recusa _) -> removerSeVazia trabalho
        _ -> pure ()
      pure resultado
  where
    entrada = demandaEntrada (ctxDemanda ctx)
    evidencia = caminhoLocal raiz entrada

-- | Etapa do IPED: processa o que o PA gerou (o UFDR) ou a imagem .E01,
-- compacta os resultados e devolve a mensagem de fim da demanda.
etapaIPED :: Contexto -> FilePath -> ConfigIPED -> CaminhoCompartilhado -> Passo MsgDoWorker
etapaIPED ctx raiz configIPED resultado =
  case (demandaEntradaIped demanda, tipoDaEntrada (demandaEntrada demanda)) of
    (Nothing, _) -> pure (Left (Falha "A demanda chegou ao IPED sem o que processar (o UFDR gerado pelo PA ou a imagem .E01)."))
    (_, Nothing) -> pure (Left (Falha ("A evidência da demanda não é um .ufdx nem um .E01: " <> unCaminho (demandaEntrada demanda) <> ".")))
    (Just entrada, Just tipo) -> do
      trabalho <- novaPastaDeTrabalho ctx
      let arquivo = caminhoLocal raiz entrada
          -- Sem o PA, é o IPED que começa a pasta de resultados
          prepararSaida = case tipo of
            ImagemE01 -> prepararPasta ctx (pastaDeFalha ctx raiz)
            ExtracaoCellebrite -> verificarSaidaIped (ctxPasta ctx) tipo
      comoFalha (verificarEntrada arquivo) >>? \() ->
        comoFalha prepararSaida >>? \() ->
        comoFalha (criarPastaTrabalho ctx trabalho) >>? \() ->
        executarIPED ctx tipo (ipedPrograma configIPED) trabalho arquivo >>? \() ->
        compactarResultados ctx tipo (ipedCompactador configIPED) trabalho >>? \() ->
        enviarResultados ctx trabalho >>? \() -> do
          -- Só depois de o envio ser confirmado; numa falha, a pasta fica para diagnóstico
          removerPastaDeTrabalho ctx trabalho
          pure (Right (DemandaConcluida (ctxDemandaId ctx) resultado))
  where
    demanda = ctxDemanda ctx

-- | A pasta local desta execução da demanda, dentro da pasta de trabalho do
-- worker. Uma por tentativa: a data evita misturar com restos de uma demanda de
-- mesmo número de um banco anterior.
novaPastaDeTrabalho :: Contexto -> IO FilePath
novaPastaDeTrabalho ctx = do
  agora <- getZonedTime
  pure (cfgPastaTrabalho (ambConfig (ctxAmbiente ctx))
          </> ("demanda-" <> show (unDemandaId (ctxDemandaId ctx)) <> "_"
               <> formatTime defaultTimeLocale "%Y%m%d-%H%M%S" agora))

-- | Cria a pasta local em que o programa da etapa grava a saída.
criarPastaTrabalho :: Contexto -> FilePath -> IO (Either Text ())
criarPastaTrabalho ctx trabalho = do
  criada <- tentar (createDirectoryIfMissing True trabalho)
  case criada of
    Left e -> pure (Left ("Não foi possível criar a pasta de trabalho " <> T.pack trabalho <> ": " <> T.pack (show e)))
    Right () -> Right () <$ anotar ctx ("pasta de trabalho local: " <> T.pack trabalho)

-- | Apaga a pasta de trabalho depois de os resultados terem sido enviados. Um
-- problema aqui não afeta a demanda: só fica registrado.
removerPastaDeTrabalho :: Contexto -> FilePath -> IO ()
removerPastaDeTrabalho ctx trabalho = do
  removida <- tentar (removeDirectoryRecursive trabalho)
  case removida of
    Left e -> anotar ctx ("não foi possível apagar a pasta de trabalho " <> T.pack trabalho <> ": " <> T.pack (show e))
    Right () -> anotar ctx ("pasta de trabalho " <> T.pack trabalho <> " apagada")

-- | O arquivo a processar precisa existir. O orquestrador confere a evidência no
-- envio do formulário, mas a pasta pode ter mudado até a etapa começar.
verificarEntrada :: FilePath -> IO (Either Text ())
verificarEntrada arquivo = do
  existe <- doesFileExist arquivo
  pure $ if existe
    then Right ()
    else Left ("O arquivo a processar não existe: " <> T.pack arquivo <> ".")

-- | Para onde vai a pasta de resultados parcial de uma demanda que está sendo
-- refeita ("Tentar novamente"); Nothing numa demanda comum.
pastaDeFalha :: Contexto -> FilePath -> Maybe FilePath
pastaDeFalha ctx raiz = do
  anterior <- demandaRefazDe demanda
  pure (caminhoLocal raiz (caminhoDaPastaDeFalha anterior (caminhoDoResultado (demandaSP demanda) (demandaEntrada demanda))))
  where
    demanda = ctxDemanda ctx

-- | Cria a pasta de resultados. Uma pasta que já tenha conteúdo não é usada,
-- para nunca gravar por cima de um processamento anterior. Numa demanda que
-- refaz outra com erro, o conteúdo da tentativa anterior é movido para
-- @guardarEm@ (nada é apagado) e a pasta recomeça vazia.
prepararPasta :: Contexto -> Maybe FilePath -> IO (Either Text ())
prepararPasta ctx guardarEm = do
  let pasta = ctxPasta ctx
  existe <- doesDirectoryExist pasta
  conteudo <- if existe then listDirectory pasta else [] <$ createDirectoryIfMissing True pasta
  case (null conteudo, guardarEm) of
    (True, _) -> pure (Right ())
    (False, Nothing) -> pure $ Left $ "A pasta de resultados já existe e não está vazia: " <> T.pack pasta
      <> ". Ela não é usada, para não misturar resultados de processamentos diferentes."
    (False, Just destino) -> do
      ocupado <- doesPathExist destino
      if ocupado
        then pure $ Left $ "A pasta de resultados " <> T.pack pasta <> " tem conteúdo da tentativa anterior, mas "
          <> T.pack destino <> ", onde ele seria guardado, já existe."
        else do
          movido <- tentar (renameDirectory pasta destino >> createDirectoryIfMissing True pasta)
          case movido of
            Left e -> pure $ Left $ "Não foi possível guardar o conteúdo da tentativa anterior em "
              <> T.pack destino <> ": " <> T.pack (show e)
            Right () -> Right () <$ anotar ctx ("conteúdo da tentativa anterior movido para " <> T.pack destino)

-- | A saída do IPED não pode ter conteúdo de um processamento anterior.
verificarSaidaIped :: FilePath -> TipoEvidencia -> IO (Either Text ())
verificarSaidaIped pasta tipo = do
  let saida = pasta </> subpastaProcessadosIPED tipo
  existe <- doesDirectoryExist saida
  conteudo <- if existe then listDirectory saida else pure []
  pure $ if null conteudo
    then Right ()
    else Left ("A pasta de saída do IPED já existe e não está vazia: " <> T.pack saida
               <> ". Ela não é usada, para não misturar resultados de processamentos diferentes.")

-- | Remove a pasta de resultados se ela só tiver pastas vazias (ex.: a do
-- Physical Analyzer, criada antes de uma recusa), para que a próxima tentativa
-- (talvez em outro worker) não a encontre ocupada. Nenhum arquivo é apagado.
removerSeVazia :: FilePath -> IO ()
removerSeVazia pasta = do
  r <- tentar (removerPastasVazias pasta)
  case r of
    Left e -> registrar "Execução" ("não foi possível remover a pasta vazia " <> T.pack pasta <> ": " <> T.pack (show e))
    Right () -> pure ()
  where
    removerPastasVazias dir = do
      existe <- doesDirectoryExist dir
      when existe $ do
        itens <- listDirectory dir
        forM_ itens $ \item -> do
          ehPasta <- doesDirectoryExist (dir </> item)
          when ehPasta (removerPastasVazias (dir </> item))
        restantes <- listDirectory dir
        when (null restantes) (removeDirectory dir)
