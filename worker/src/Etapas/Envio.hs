{-# LANGUAGE OverloadedStrings #-}

-- | Etapa final de cada worker (PA e IPED): leva os resultados, produzidos na
-- pasta de trabalho local, para a pasta de resultados da demanda na pasta
-- compartilhada.
--
-- O Physical Analyzer e o IPED escrevem muitos arquivos, o que é lento numa
-- pasta de rede; por isso trabalham no disco local, e a pasta compartilhada
-- recebe os arquivos prontos, copiados em sequência.
--
-- Os arquivos são copiados primeiro para uma pasta temporária dentro da pasta
-- de resultados e só depois recebem os nomes finais, com o .7z por último. Assim
-- a pasta de resultados nunca mostra uma saída pela metade como se estivesse
-- completa, e a etapa só termina depois de a cópia ser confirmada (ver
-- "CopiaArquivos").
module Etapas.Envio
  ( enviarResultados
  ) where

import Control.Monad (filterM, forM_)
import Data.List (partition, sort)
import qualified Data.Text as T
import System.Directory (doesPathExist, listDirectory, removeDirectory, renamePath)
import System.FilePath ((</>))

import CopiaArquivos (ResumoCopia (..), copiarArvore)
import Domain.Pastas (arquivoCompactado)
import Domain.Types (EtapaProcessamento (EnviandoResultados))
import Etapas.Contexto
import Util (tentar)

-- | Pasta temporária, dentro da pasta de resultados, em que o envio é feito.
pastaDeEnvio :: FilePath
pastaDeEnvio = "_enviando"

-- | Envia o conteúdo da pasta de trabalho para a pasta de resultados da demanda.
-- Não apaga nada da pasta de trabalho: quem chama decide.
enviarResultados :: Contexto -> FilePath -> Passo ()
enviarResultados ctx trabalho = do
  etapa ctx EnviandoResultados
  nomes <- sort <$> listDirectory trabalho
  -- O .7z por último: é o que indica que o resto já está no lugar
  let (compactado, demais) = partition (== arquivoCompactado) nomes
      itens = demais <> compactado
  ocupados <- filterM (doesPathExist . (destino </>)) (pastaDeEnvio : itens)
  case ocupados of
    ocupado : _ -> pure $ Left $ Falha $
      "Os resultados não foram enviados: " <> T.pack (destino </> ocupado) <> " já existe."
    [] -> do
      anotar ctx ("enviando " <> T.pack (show (length itens)) <> " itens de " <> T.pack trabalho
                  <> " para " <> T.pack destino)
      enviado <- tentar $ do
        resumo <- copiarArvore trabalho temporaria
        forM_ itens $ \item -> renamePath (temporaria </> item) (destino </> item)
        removeDirectory temporaria
        pure resumo
      case enviado of
        Left e -> pure $ Left $ Falha $
          "Não foi possível enviar os resultados para " <> T.pack destino <> ": " <> T.pack (show e)
            <> ". Os arquivos continuam em " <> T.pack trabalho <> "."
        Right resumo -> do
          anotar ctx ("resultados enviados e conferidos: " <> T.pack (show (rcArquivos resumo))
                      <> " arquivos, " <> T.pack (show (rcBytes resumo)) <> " bytes")
          pure (Right ())
  where
    destino = ctxPasta ctx
    temporaria = destino </> pastaDeEnvio
