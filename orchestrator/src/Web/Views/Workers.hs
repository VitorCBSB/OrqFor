{-# LANGUAGE OverloadedStrings #-}

-- | Painel das máquinas (workers): cadastro, conexão e o que cada uma está fazendo.
module Web.Views.Workers
  ( fragmentoWorkers
  ) where

import Control.Monad (forM_, unless)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Lucid

import Database (WorkerCadastrado (..))
import qualified Data.Text as T
import Domain.Types (EstadoWorker (..), WorkerId (..), codigoTipoWorker)
import Log (exibirDemanda)
import Web.Views.Layout (corErro, formatarHoraBrasilia)

-- | Recebe os workers cadastrados e o estado dos que estão conectados.
fragmentoWorkers :: [WorkerCadastrado] -> Map WorkerId EstadoWorker -> Html ()
fragmentoWorkers [] _ =
  p_ $ small_ "Nenhuma máquina cadastrada. Cadastre com \"orchestrator worker adicionar ID --tipo pa|iped\"."
fragmentoWorkers workers conectados =
  table_ $ do
    thead_ $
      tr_ $ do
        th_ "Máquina"
        th_ "Tipo"
        th_ "Situação"
        th_ "Último contato"
    tbody_ $
      forM_ workers $ \w -> tr_ $ do
        td_ $ toHtml (unWorkerId (wcId w))
        td_ $ toHtml (T.toUpper (codigoTipoWorker (wcTipo w)))
        td_ $ do
          situacao (Map.lookup (wcId w) conectados)
          unless (wcAtivo w) $ do
            br_ []
            small_ "Inativa: não recebe demandas novas"
        td_ $ toHtml (maybe "nunca" formatarHoraBrasilia (wcUltimoContato w))
  where
    situacao :: Maybe EstadoWorker -> Html ()
    situacao Nothing = "Desconectada"
    situacao (Just Livre) = "Livre"
    situacao (Just (Ocupada did)) = toHtml ("Processando a demanda " <> exibirDemanda did)
    situacao (Just (Indisponivel motivo)) = do
      span_ [style_ corErro] "Indisponível"
      br_ []
      small_ (toHtml motivo)
