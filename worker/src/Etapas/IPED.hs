{-# LANGUAGE OverloadedStrings #-}

-- | Etapa do IPED: processa o UFDR gerado pelo Physical Analyzer, ou a imagem
-- .E01, e grava o hash da lista de arquivos que o IPED produz. A saída vai para
-- a pasta de trabalho local (ver "Etapas.Envio" para o envio à pasta
-- compartilhada); só a entrada é lida da pasta compartilhada.
module Etapas.IPED
  ( executarIPED
  ) where

import Control.Monad (filterM)
import qualified Data.Text as T
import System.Directory (doesFileExist)
import System.FilePath ((</>))

import Ambiente (Ambiente (..))
import ArquivosDemanda (arquivoLogIped)
import ConfigWorker (Programa)
import Domain.Pastas (TipoEvidencia, subpastaProcessadosIPED)
import Domain.Types
import Etapas.Contexto
import Etapas.Programa
import HashArquivo (gravarHashRegistrado)

executarIPED :: Contexto -> TipoEvidencia -> Programa -> FilePath -> FilePath -> Passo ()
executarIPED ctx tipo iped trabalho entrada = do
  etapa ctx ExecutandoIPED
  rodar ctx "IPED" iped trabalho
    (["-d", entrada, "-o", saida, "--portable", "-log", logIped]
      <> argumentosPerfilIped (perfilIPED (demandaConfig (ctxDemanda ctx))))
    opcoesPadrao >>? \() ->
    comoFalha (gravarHashListaIped ctx saida)
  where
    saida = trabalho </> subpastaProcessadosIPED tipo
    logIped = arquivoLogIped (ambDirLogs (ctxAmbiente ctx)) (ctxDemandaId ctx)

-- | Perfil de processamento do IPED escolhido no formulário. O perfil padrão
-- é o que o IPED usa quando nenhum é informado.
argumentosPerfilIped :: IPEDProfile -> [String]
argumentosPerfilIped IPEDDefault = []
argumentosPerfilIped perfil = ["-profile", T.unpack (codigoPerfil perfil)]

-- | Nomes da lista de arquivos que o IPED grava na pasta de saída, conforme o
-- idioma em que ele roda. Vale o primeiro que existir.
nomesListaIped :: [FilePath]
nomesListaIped = ["FileList.csv", "Lista de Arquivos.csv"]

-- | Hash da lista de arquivos gerada pelo IPED, para a conferência posterior
-- da integridade do processamento.
gravarHashListaIped :: Contexto -> FilePath -> IO (Either T.Text ())
gravarHashListaIped ctx saidaIped = do
  existentes <- filterM (doesFileExist . (saidaIped </>)) nomesListaIped
  case existentes of
    [] -> pure (Left ("O IPED terminou, mas não gerou a lista de arquivos em " <> T.pack saidaIped
                      <> " (procurada como " <> T.intercalate " e " (map T.pack nomesListaIped) <> ")."))
    nomeLista : _ -> gravarHashRegistrado (anotar ctx) (saidaIped </> nomeLista)
