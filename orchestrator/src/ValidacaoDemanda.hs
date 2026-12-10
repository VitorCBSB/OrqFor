{-# LANGUAGE OverloadedStrings #-}

-- | Conferências feitas no envio do formulário, antes de a demanda entrar na
-- fila: um caminho errado é avisado na hora, e não quando um worker pegar a
-- demanda. O worker repete as conferências da pasta, que pode mudar até lá.
module ValidacaoDemanda
  ( validarNovaDemanda
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath ((</>))

import Database (DBPool, demandaEmAndamentoDaSPDB)
import Domain.Pastas (arquivoEvidencia, caminhoDaEntrada, caminhoDoResultado, caminhoLocal)
import Domain.Types
import Log (exibirDemanda)

-- | Devolve a pasta de entrada (relativa à raiz compartilhada) ou o motivo da
-- recusa. Sem a raiz da pasta compartilhada configurada, só o formato do
-- caminho e as demandas em andamento são conferidos.
validarNovaDemanda :: DBPool -> Maybe FilePath -> SolicitacaoPericial -> Text -> IO (Either Text CaminhoCompartilhado)
validarNovaDemanda pool mRaiz sp digitado = case caminhoDaEntrada digitado of
  Left motivo -> pure (Left motivo)
  Right entrada -> do
    emAndamento <- demandaEmAndamentoDaSPDB pool sp
    case (emAndamento, mRaiz) of
      (Just did, _) -> pure $ Left $
        "Já existe uma demanda em andamento para a SP " <> exibirSP <> " (" <> exibirDemanda did
          <> "). Os resultados das duas iriam para a mesma pasta, " <> unCaminho resultado <> "."
      (Nothing, Nothing) -> pure (Right entrada)
      (Nothing, Just raiz) -> conferirPastas raiz entrada
  where
    resultado = caminhoDoResultado sp
    exibirSP = T.pack (show (numero sp)) <> "/" <> T.pack (show (ano sp))

    conferirPastas raiz entrada = do
      temEvidencia <- doesFileExist (caminhoLocal raiz entrada </> arquivoEvidencia)
      let pastaResultado = caminhoLocal raiz resultado
      existeResultado <- doesDirectoryExist pastaResultado
      ocupada <- if existeResultado then not . null <$> listDirectory pastaResultado else pure False
      pure (avaliar entrada temEvidencia ocupada)

    avaliar entrada temEvidencia ocupada
      | not temEvidencia = Left $
          "Não há " <> T.pack arquivoEvidencia <> " em " <> unCaminho entrada
            <> ". Confira o caminho, que deve partir da pasta Demandas."
      | ocupada = Left $
          "A pasta " <> unCaminho resultado <> " já tem resultados. Ela não é usada de novo, para não \
          \misturar resultados de processamentos diferentes."
      | otherwise = Right entrada
