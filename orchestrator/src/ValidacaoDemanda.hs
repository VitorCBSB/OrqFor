{-# LANGUAGE OverloadedStrings #-}

-- | Conferências feitas no envio do formulário, antes de as demandas entrarem
-- na fila: um caminho errado é avisado na hora, e não quando um worker pegar a
-- demanda. O worker repete as conferências da pasta, que pode mudar até lá.
--
-- Cada pasta informada vira uma demanda, com os resultados numa pasta própria
-- (ver 'Domain.Pastas.caminhoDoResultado'). Uma demanda é recusada se os
-- resultados dela fossem cair na mesma pasta que os de outra, ou dentro dela.
module ValidacaoDemanda
  ( Validacao (..)
  , validarNovasDemandas
  , conflitoEmAndamento
  , limiteAvisoCaminho
  ) where

import Control.Monad (filterM)
import Data.Text (Text)
import qualified Data.Text as T
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath ((</>))

import Database (DBPool, entradasEmAndamentoDaSPDB)
import Domain.Pastas
import Domain.Types
import Log (exibirDemanda)

data Validacao = Validacao
  { vItens  :: [Either Text CaminhoCompartilhado]
    -- ^ Um item por pasta informada, na mesma ordem: a entrada (relativa à
    -- raiz compartilhada) ou o motivo da recusa
  , vAvisos :: [Text]
    -- ^ Problemas que não impedem o envio (ex.: caminho de resultados longo)
  }

-- | Tamanho, em caracteres, a partir do qual o caminho de resultados (relativo
-- à raiz compartilhada) gera um aviso. No Windows, muitos programas falham com
-- caminhos acima de 260 caracteres; ao caminho relativo ainda se somam a pasta
-- da máquina worker (40 a 50 caracteres) e as subpastas criadas pelo IPED.
limiteAvisoCaminho :: Int
limiteAvisoCaminho = 100

-- | Sem a raiz da pasta compartilhada configurada, o que depende da pasta
-- (existência da extração, resultados já gravados) não é conferido.
validarNovasDemandas :: DBPool -> Maybe FilePath -> SolicitacaoPericial -> [Text] -> IO Validacao
validarNovasDemandas pool mRaiz sp digitados = do
  emAndamento <- entradasEmAndamentoDaSPDB pool sp
  let formatos = map caminhoDaEntrada digitados
      itens = [ formato >>= conferirNoEnvio i >>= semConflito emAndamento
              | (i, formato) <- zip [0 :: Int ..] formatos ]
      conferirNoEnvio i entrada
        | any (sobrepostos entrada) [ e | (j, Right e) <- zip [0 :: Int ..] formatos, j < i ] = Left
            "Esta pasta é igual a outra deste envio, ou fica dentro dela ou acima dela: os resultados se misturariam."
        | otherwise = Right entrada
  conferidos <- mapM (either (pure . Left) conferirPastas) itens
  pure Validacao
    { vItens = conferidos
    , vAvisos = [ aviso | Right entrada <- conferidos, Just aviso <- [avisoTamanho entrada] ]
    }
  where
    semConflito emAndamento entrada = maybe (Right entrada) Left (conflitoEmAndamento emAndamento entrada)

    conferirPastas entrada = case mRaiz of
      Nothing -> pure (Right entrada)
      Just raiz -> conferirNaPasta raiz sp entrada

    avisoTamanho entrada
      | T.length resultado > limiteAvisoCaminho = Just $
          "Os resultados de " <> unCaminho entrada <> " iriam para " <> resultado <> ", com "
            <> T.pack (show (T.length resultado)) <> " caracteres. No Windows, muitos programas falham com \
            \caminhos acima de 260 caracteres, e a esse caminho ainda se somam a pasta da máquina worker e \
            \as subpastas criadas pelo IPED. Se possível, encurte os nomes das pastas."
      | otherwise = Nothing
      where
        resultado = unCaminho (caminhoDoResultado sp entrada)

-- | Se os resultados da entrada cairiam na mesma pasta que os de uma demanda em
-- andamento da mesma SP (entradas iguais), ou dentro dela ou acima dela
-- (entradas aninhadas). Usada também dentro da transação que grava as demandas.
conflitoEmAndamento :: [(DemandaId, CaminhoCompartilhado)] -> CaminhoCompartilhado -> Maybe Text
conflitoEmAndamento emAndamento entrada =
  case [ par | par@(_, outra) <- emAndamento, sobrepostos entrada outra ] of
    [] -> Nothing
    (did, outra) : _
      | contidoEm entrada outra && contidoEm outra entrada -> Just $
          "Já existe uma demanda em andamento (" <> exibirDemanda did <> ") para esta mesma pasta."
      | otherwise -> Just $
          "Já existe uma demanda em andamento (" <> exibirDemanda did <> ") para " <> unCaminho outra
            <> ", e os resultados de uma ficariam dentro da pasta de resultados da outra."

-- | Conferências na pasta compartilhada.
conferirNaPasta :: FilePath -> SolicitacaoPericial -> CaminhoCompartilhado -> IO (Either Text CaminhoCompartilhado)
conferirNaPasta raiz sp entrada = do
  temEvidencia <- doesFileExist (caminhoLocal raiz entrada </> arquivoEvidencia)
  let resultado = caminhoDoResultado sp entrada
      pastaResultado = caminhoLocal raiz resultado
  existe <- doesDirectoryExist pastaResultado
  ocupada <- if existe then not . null <$> listDirectory pastaResultado else pure False
  -- Pastas acima da de resultados, dentro da pasta da SP, que já guardam os
  -- resultados de outro processamento
  let componentes = componentesCaminho resultado
      acima = [ juntarComponentes (take k componentes) | k <- [3 .. length componentes - 1] ]
  comResultados <- filterM (temResultados . caminhoLocal raiz) acima
  pure (avaliar resultado temEvidencia ocupada comResultados)
  where
    temResultados dir = (||) <$> doesDirectoryExist (dir </> subpastaProcessadosPA) <*> doesFileExist (dir </> arquivoCompactado)

    avaliar resultado temEvidencia ocupada comResultados
      | not temEvidencia = Left $
          "Não há " <> T.pack arquivoEvidencia <> " em " <> unCaminho entrada
            <> ". Confira o caminho, que deve partir da pasta Demandas."
      | ocupada = Left $
          "A pasta de resultados " <> unCaminho resultado <> " já tem conteúdo. Ela não é usada de novo, \
          \para não misturar resultados de processamentos diferentes."
      | outra : _ <- comResultados = Left $
          "Os resultados iriam para dentro de " <> unCaminho outra
            <> ", que já tem os resultados de outro processamento."
      | otherwise = Right entrada
