{-# LANGUAGE OverloadedStrings #-}

module Web.Views.Demandas
  ( paginaDemandas
  , fragmentoListaDemandas
  ) where

import Control.Monad (forM_, when)
import Data.Map.Strict (Map)
import Data.Text (Text, pack)
import Lucid
import Lucid.Base (makeAttribute)
import Web.Views.Layout
import Web.Views.Workers (fragmentoWorkers)

import Database
import EstadoDemanda (EstadoDemanda (EstadoErro), codigoEstado)
import Domain.Pastas (relativoAEntradas)
import Domain.Types (CaminhoCompartilhado (..), DemandaId (..), EstadoWorker, Matricula (..), WorkerId (..))
import Filtro
import Log (exibirDemanda)

paginaDemandas
  :: FiltroDemandas
  -> (Int, [DemandaResumo])
  -> ([WorkerCadastrado], Map WorkerId EstadoWorker)
  -> Html ()
paginaDemandas filtro resultado (workers, conectados) = layoutBase "Orquestrador PA / IPED" $ do
  div_ [style_ "display: flex; justify-content: space-between; align-items: center;"] $ do
    h1_ "Fila de Execução"
    a_ [href_ "/nova-demanda", role_ "button"] "+ Nova Demanda"
  h2_ [style_ "font-size: 1.1rem; margin-bottom: 0.5rem;"] "Máquinas"
  div_ [ id_ "container-workers"
       , makeAttribute "hx-get" "/fragmento-workers"
       , makeAttribute "hx-trigger" "every 5s"
       , makeAttribute "hx-swap" "innerHTML"
       ] $
    fragmentoWorkers workers conectados

  barraFiltros filtro

  -- Atualiza a lista a cada 5 s buscando apenas o fragmento (htmx), sempre com
  -- os valores atuais da barra de filtros
  div_ [ id_ "container-fila"
       , makeAttribute "hx-get" "/fragmento-demandas"
       , makeAttribute "hx-trigger" "every 5s"
       , makeAttribute "hx-include" "#filtros"
       , makeAttribute "hx-swap" "innerHTML"
       ] $
    fragmentoListaDemandas filtro resultado

-- | Barra de filtros. Com htmx, a lista é atualizada enquanto o usuário digita
-- (após 300 ms sem digitar) ou muda a seleção; sem htmx, o formulário funciona
-- como um GET comum para "/".
barraFiltros :: FiltroDemandas -> Html ()
barraFiltros (FiltroDemandas busca situacao somenteUrgentes) =
  form_ [ id_ "filtros"
        , action_ "/"
        , method_ "get"
        , makeAttribute "hx-get" "/fragmento-demandas"
        , makeAttribute "hx-target" "#container-fila"
        , makeAttribute "hx-swap" "innerHTML"
        , makeAttribute "hx-trigger" "input changed delay:300ms from:#busca, change, submit"
        ] $
    div_ [class_ "grid", style_ "align-items: center;"] $ do
      input_ [ type_ "search"
             , id_ "busca"
             , name_ "busca"
             , value_ busca
             , placeholder_ "Buscar por nome, matrícula ou SP (ex.: 3194/2026)"
             , makeAttribute "aria-label" "Buscar"
             ]
      select_ [name_ "situacao", makeAttribute "aria-label" "Situação"] $
        forM_ [minBound .. maxBound] $ \s ->
          option_ ([value_ (codigoSituacao s)] <> [selected_ "" | s == situacao])
            (toHtml (rotuloSituacao s))
      campoCheckbox "Somente urgentes" "urgentes" somenteUrgentes

fragmentoListaDemandas :: FiltroDemandas -> (Int, [DemandaResumo]) -> Html ()
fragmentoListaDemandas filtro (_, [])
  | filtro == filtroVazio = p_ "Nenhuma demanda registrada no banco de dados."
  | otherwise             = p_ "Nenhuma demanda encontrada com esses filtros."
fragmentoListaDemandas _ (total, demandas) = do
  p_ [style_ "margin-bottom: 0.5rem;"] $ small_ $ do
    toHtml (contagem total)
    if total > length demandas
      then toHtml (" (exibindo as " <> pack (show (length demandas)) <> " mais recentes)")
      else pure ()
  table_ $ do
    thead_ $
      tr_ $ do
        th_ "ID"
        th_ "Solicitante"
        th_ "SP"
        th_ "Status"
        th_ "Máquina"
        th_ "Submetida Em"
        th_ "Logs"
    tbody_ $
      mapM_ renderLinha demandas
  where
    contagem :: Int -> Text
    contagem 1 = "1 demanda encontrada"
    contagem n = pack (show n) <> " demandas encontradas"

    renderLinha :: DemandaResumo -> Html ()
    renderLinha d = tr_ $ do
      td_ $ do
        strong_ (toHtml (exibirDemanda (drId d)))
        forM_ (drRefazDe d) $ \anterior -> do
          br_ []
          small_ (toHtml ("refaz a " <> exibirDemanda anterior))
        if drUrgente d
          then span_ [style_ "margin-left: 0.5rem; color: #c62828; font-weight: bold"] "[URGENTE]"
          else pure ()
      td_ $ toHtml (drUsuarioNome d <> " (" <> unMatricula (drMatricula d) <> ")")
      td_ $ do
        toHtml ((pack $ show $ drSPNum d) <> "/" <> (pack $ show $ drSPAno d))
        br_ []
        small_ (toHtml (exibirEntrada (drEntrada d)))
      td_ $ do
        toHtml (drEstadoDesc d)
        forM_ (drMensagemErro d) $ \mensagem -> do
          br_ []
          small_ [style_ corErro] (toHtml mensagem)
        -- Só uma vez por demanda; a página de confirmação confere o resto
        when (drEstadoCodigo d == codigoEstado EstadoErro) $ do
          br_ []
          case drRefeitaComo d of
            Just nova -> small_ (toHtml ("refeita como " <> exibirDemanda nova))
            Nothing -> small_ (a_ [href_ ("/demandas/" <> pack (show (unDemandaId (drId d))) <> "/refazer")]
                                  "Tentar novamente")
      td_ $ case (drWorkerPA d, drWorkerIPED d) of
        (Nothing, Nothing) -> "-"
        (pa, iped) -> do
          forM_ pa $ \w -> div_ (toHtml ("PA: " <> unWorkerId w))
          forM_ iped $ \w -> div_ (toHtml ("IPED: " <> unWorkerId w))
      td_ $ toHtml (formatarHoraBrasilia $ drSubmetidaEm d)
      td_ $ if drLogsRecebidos d
        then a_ [ href_ ("/demandas/" <> pack (show (unDemandaId (drId d))) <> "/logs.zip")
                , title_ "Baixar os logs (.zip)"
                , makeAttribute "aria-label" "Baixar os logs da demanda"
                ] iconeZip
        else "-"

-- | Ícone de arquivo compactado (documento com zíper).
iconeZip :: Html ()
iconeZip = toHtmlRaw
  ("<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"22\" height=\"22\" viewBox=\"0 0 24 24\" fill=\"none\" \
   \stroke=\"currentColor\" stroke-width=\"1.6\" stroke-linecap=\"round\" stroke-linejoin=\"round\" aria-hidden=\"true\">\
   \<path d=\"M14 2H6a2 2 0 0 0-2 2v16a2 2 0 0 0 2 2h12a2 2 0 0 0 2-2V8z\"/><path d=\"M14 2v6h6\"/>\
   \<path d=\"M9 4h1M11 6h1M9 8h1M11 10h1M9 12h1\"/><rect x=\"9\" y=\"14\" width=\"3\" height=\"4\" rx=\"0.5\"/></svg>" :: Text)

-- | Pasta de entrada como o perito a digitou: sem o "Demandas/" inicial.
exibirEntrada :: CaminhoCompartilhado -> Text
exibirEntrada = unCaminho . relativoAEntradas
