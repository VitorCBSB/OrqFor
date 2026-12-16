{-# LANGUAGE OverloadedStrings #-}

-- | Página de confirmação de "Tentar novamente" para uma demanda com erro:
-- explica o que vai acontecer antes de a nova demanda ser criada.
module Web.Views.RefazerDemanda
  ( DadosRefazer (..)
  , paginaRefazer
  ) where

import Control.Monad (forM_, when)
import Data.Text (Text, pack)
import Lucid

import Domain.Pastas (TipoEvidencia (..), relativoAEntradas, tipoDaEntrada)
import Domain.Types (CaminhoCompartilhado (..), DemandaId (..))
import Log (exibirDemanda)
import Web.Views.Layout (corErro, layoutBase)

data DadosRefazer = DadosRefazer
  { drfId         :: DemandaId
  , drfSP         :: Text
  , drfEvidencia  :: CaminhoCompartilhado
  , drfErro       :: Maybe Text
    -- ^ O erro da tentativa anterior
  , drfResultado  :: CaminhoCompartilhado
    -- ^ Pasta de resultados da evidência
  , drfGuardada   :: CaminhoCompartilhado
    -- ^ Para onde vai o conteúdo parcial dessa pasta, se houver
  , drfAviso      :: Maybe Text
    -- ^ O que impede de refazer a demanda, ou o motivo de a nova demanda ter
    -- sido recusada
  , drfPodeRefazer :: Bool
  }

paginaRefazer :: DadosRefazer -> Html ()
paginaRefazer dados = layoutBase "Tentar novamente" $ do
  h1_ (toHtml ("Tentar novamente a demanda " <> exibirDemanda (drfId dados)))
  forM_ (drfAviso dados) $ \motivo ->
    p_ [style_ corErro] (strong_ (toHtml motivo))
  p_ $ do
    "SP " >> toHtml (drfSP dados)
    br_ []
    "Evidência: " >> toHtml (unCaminho (relativoAEntradas (drfEvidencia dados)))
  forM_ (drfErro dados) $ \erro ->
    p_ $ do
      "Erro da tentativa anterior: "
      small_ [style_ corErro] (toHtml erro)
  when (drfPodeRefazer dados) $ do
    article_ $ do
      p_ (strong_ "O que vai acontecer:")
      ul_ $ do
        li_ (toHtml ("Será criada uma nova demanda, com os mesmos dados (solicitante, SP, perfil do IPED e \
                     \urgência) e a mesma evidência. A demanda " <> exibirDemanda (drfId dados)
                     <> " continua na lista, com os logs, marcada como refeita."))
        li_ (toHtml (processamento (tipoDaEntrada (drfEvidencia dados))))
        li_ (toHtml ("Se a pasta " <> unCaminho (drfResultado dados) <> " tiver conteúdo da tentativa anterior, \
                     \ele será movido, sem apagar nada, para " <> unCaminho (drfGuardada dados)
                     <> ". Quem move é o worker, quando começa a nova demanda."))
    form_ [action_ ("/demandas/" <> pack (show (unDemandaId (drfId dados))) <> "/refazer"), method_ "post"] $
      button_ [type_ "submit"] "Tentar novamente"
  a_ [href_ "/", role_ "button", class_ "secondary outline"] "Voltar"
  where
    processamento :: Maybe TipoEvidencia -> Text
    processamento (Just ImagemE01) = "O processamento recomeça do início: a imagem .E01 vai direto para o IPED."
    processamento _ = "O processamento recomeça do início: primeiro o PA e depois o IPED."
