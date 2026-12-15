{-# LANGUAGE OverloadedStrings #-}

-- | Conferências feitas no envio do formulário, antes de as demandas entrarem
-- na fila: um caminho errado é avisado na hora, e não quando um worker pegar a
-- demanda. O worker repete as conferências da evidência, que pode mudar até lá.
--
-- Em cada pasta informada, as evidências (.ufdx e .E01, ver
-- 'Domain.Pastas.TipoEvidencia') são procuradas também nas subpastas. Uma pasta
-- com uma evidência não é percorrida mais a fundo. Cada evidência encontrada
-- vira uma demanda, com os resultados numa pasta própria (ver
-- 'Domain.Pastas.caminhoDoResultado'). O envio é recusado se uma pasta tiver
-- mais de uma evidência, ou se os resultados de uma evidência fossem cair na
-- mesma pasta que os de outra demanda, ou dentro dela.
module ValidacaoDemanda
  ( Validacao (..)
  , validarNovasDemandas
  , conflitoEmAndamento
  , limiteAvisoCaminho
  ) where

import Control.Monad (filterM, forM)
import Data.List (nub, sort)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory, pathIsSymbolicLink)
import System.FilePath ((</>))

import Database (DBPool, entradasEmAndamentoDaSPDB)
import Domain.Pastas
import Domain.Types
import Log (exibirDemanda)
import Util (tentar)

data Validacao = Validacao
  { vItens  :: [Either [Text] [CaminhoCompartilhado]]
    -- ^ Um item por pasta informada, na mesma ordem: as evidências encontradas
    -- nela (relativas à raiz compartilhada), ou os motivos da recusa
  , vAvisos :: [Text]
    -- ^ Problemas que não impedem o envio (ex.: caminho de resultados longo)
  }

-- | Tamanho, em caracteres, a partir do qual o caminho de resultados (relativo
-- à raiz compartilhada) gera um aviso. No Windows, muitos programas falham com
-- caminhos acima de 260 caracteres; ao caminho relativo ainda se somam a pasta
-- da máquina worker (40 a 50 caracteres) e as subpastas criadas pelo IPED.
limiteAvisoCaminho :: Int
limiteAvisoCaminho = 100

validarNovasDemandas :: DBPool -> FilePath -> SolicitacaoPericial -> [Text] -> IO Validacao
validarNovasDemandas pool raiz sp digitados = do
  emAndamento <- entradasEmAndamentoDaSPDB pool sp
  let formatos = map caminhoDaEntrada digitados
      pastas = [ either (Left . pure) (naoSobreposta i) formato | (i, formato) <- zip [0 :: Int ..] formatos ]
      -- Pastas sobrepostas teriam as mesmas evidências encontradas duas vezes
      naoSobreposta i pasta
        | any (sobrepostos pasta) [ p | (j, Right p) <- zip [0 :: Int ..] formatos, j < i ] = Left
            ["Esta pasta é igual a outra deste envio, ou fica dentro dela ou acima dela: as mesmas evidências \
             \seriam encontradas duas vezes."]
        | otherwise = Right pasta
  itens <- forM pastas $ either (pure . Left) $ \pasta -> do
    busca <- buscarEvidencias raiz pasta
    case busca of
      Left motivos -> pure (Left motivos)
      Right evidencias -> do
        problemas <- concat <$> forM evidencias (\evidencia ->
          map ((exibir evidencia <> ": ") <>) <$> problemasDaEvidencia raiz sp emAndamento evidencia)
        pure (if null problemas then Right evidencias else Left problemas)
  pure Validacao
    { vItens = itens
    , vAvisos = [ aviso | Right evidencias <- itens, evidencia <- evidencias, Just aviso <- [avisoTamanho evidencia] ]
    }
  where
    avisoTamanho evidencia
      | T.length resultado > limiteAvisoCaminho = Just $
          "Os resultados de " <> exibir evidencia <> " iriam para " <> resultado <> ", com "
            <> T.pack (show (T.length resultado)) <> " caracteres. No Windows, muitos programas falham com \
            \caminhos acima de 260 caracteres, e a esse caminho ainda se somam a pasta da máquina worker e \
            \as subpastas criadas pelo IPED. Se possível, encurte os nomes das pastas."
      | otherwise = Nothing
      where
        resultado = unCaminho (caminhoDoResultado sp evidencia)

-- | Caminho como o perito o vê: sem o "Demandas/" inicial.
exibir :: CaminhoCompartilhado -> Text
exibir = unCaminho . relativoAEntradas

-- | As evidências da pasta e das subpastas, em ordem alfabética. Uma pasta com
-- uma evidência não é percorrida mais a fundo; uma pasta com mais de uma é um
-- erro, porque os resultados delas iriam para a mesma pasta. Atalhos (links
-- simbólicos) para pastas não são seguidos, para a busca não entrar em ciclos.
buscarEvidencias :: FilePath -> CaminhoCompartilhado -> IO (Either [Text] [CaminhoCompartilhado])
buscarEvidencias raiz pasta = do
  existe <- doesDirectoryExist (caminhoLocal raiz pasta)
  if not existe
    then pure (Left ["A pasta não existe. Confira o caminho, que deve partir da pasta " <> pastaEntradas <> "."])
    else do
      (evidencias, problemas) <- percorrer pasta
      pure $ case (problemas, evidencias) of
        ([], []) -> Left ["Não há nenhum arquivo .ufdx ou .E01 nesta pasta nem nas subpastas dela."]
        ([], _) -> Right evidencias
        _ -> Left problemas
  where
    percorrer :: CaminhoCompartilhado -> IO ([CaminhoCompartilhado], [Text])
    percorrer dir = do
      let local = caminhoLocal raiz dir
      lido <- tentar (classificar local)
      case lido of
        Left e -> pure ([], ["Não foi possível ler a pasta " <> exibir dir <> ": " <> T.pack (show e) <> "."])
        Right (arquivos, subpastas) ->
          case [ nome | nome <- arquivos, isJust (tipoDaEvidencia nome) ] of
            [nome] -> pure ([filho dir nome], [])
            [] -> mconcat <$> mapM (percorrer . filho dir) subpastas
            nomes -> pure ([], [ "A pasta " <> exibir dir <> " tem mais de uma evidência (" <> T.intercalate ", " nomes
                                 <> "). Os resultados delas iriam para a mesma pasta: deixe cada evidência numa \
                                    \pasta própria e envie de novo." ])

    -- Nomes dos arquivos e das subpastas (sem os atalhos), em ordem alfabética
    classificar local = do
      nomes <- sort <$> listDirectory local
      tipos <- forM nomes $ \nome -> do
        let caminho = local </> nome
        arquivo <- doesFileExist caminho
        pasta' <- doesDirectoryExist caminho
        atalho <- if pasta' then pathIsSymbolicLink caminho else pure False
        pure (T.pack nome, arquivo, pasta' && not atalho)
      pure ([ n | (n, True, _) <- tipos ], [ n | (n, _, True) <- tipos ])

    filho dir nome = juntarComponentes (componentesCaminho dir <> [nome])

-- | Problemas da pasta de resultados de uma evidência: conflito com uma demanda
-- em andamento, pasta já usada ou dentro da pasta de resultados de outro
-- processamento.
problemasDaEvidencia
  :: FilePath -> SolicitacaoPericial -> [(DemandaId, CaminhoCompartilhado)] -> CaminhoCompartilhado -> IO [Text]
problemasDaEvidencia raiz sp emAndamento evidencia = case conflitoEmAndamento emAndamento evidencia of
  Just motivo -> pure [motivo]
  Nothing -> do
    let resultado = caminhoDoResultado sp evidencia
        pastaResultado = caminhoLocal raiz resultado
    existe <- doesDirectoryExist pastaResultado
    ocupada <- if existe then not . null <$> listDirectory pastaResultado else pure False
    -- Pastas acima da de resultados, dentro da pasta da SP, que já guardam os
    -- resultados de outro processamento
    let componentes = componentesCaminho resultado
        acima = [ juntarComponentes (take k componentes) | k <- [3 .. length componentes - 1] ]
    comResultados <- filterM (temResultados . caminhoLocal raiz) acima
    pure $ case comResultados of
      _ | ocupada ->
            [ "A pasta de resultados " <> unCaminho resultado <> " já tem conteúdo. Ela não é usada de novo, \
              \para não misturar resultados de processamentos diferentes." ]
      outra : _ ->
            [ "Os resultados iriam para dentro de " <> unCaminho outra
                <> ", que já tem os resultados de outro processamento." ]
      [] -> []
  where
    temResultados dir = do
      pastas <- mapM (doesDirectoryExist . (dir </>)) subpastasDeResultados
      compactado <- doesFileExist (dir </> arquivoCompactado)
      pure (or pastas || compactado)
    subpastasDeResultados = nub (concatMap subpastasCompactadas [minBound .. maxBound])

-- | Se os resultados da evidência cairiam na mesma pasta que os de uma demanda
-- em andamento da mesma SP, ou dentro dela ou acima dela (pastas de evidência
-- aninhadas). Usada também dentro da transação que grava as demandas.
conflitoEmAndamento :: [(DemandaId, CaminhoCompartilhado)] -> CaminhoCompartilhado -> Maybe Text
conflitoEmAndamento emAndamento evidencia =
  case [ par | par@(_, outra) <- emAndamento, sobrepostos pasta (pastaDaEvidencia outra) ] of
    [] -> Nothing
    (did, outra) : _
      | contidoEm pasta (pastaDaEvidencia outra) && contidoEm (pastaDaEvidencia outra) pasta -> Just $
          "Já existe uma demanda em andamento (" <> exibirDemanda did <> ") para esta mesma pasta."
      | otherwise -> Just $
          "Já existe uma demanda em andamento (" <> exibirDemanda did <> ") para " <> exibir outra
            <> ", e os resultados de uma ficariam dentro da pasta de resultados da outra."
  where
    pasta = pastaDaEvidencia evidencia
