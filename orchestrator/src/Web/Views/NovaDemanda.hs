{-# LANGUAGE OverloadedStrings #-}

module Web.Views.NovaDemanda (
  paginaNovaDemanda,
  formularioDemanda
) where

import Control.Monad (forM_)
import Data.Text (Text)
import qualified Data.Text as T

import Domain.Types (IPEDProfile, codigoPerfil)
import Web.Views.Layout
import Lucid
import Lucid.Base (makeAttribute)

paginaNovaDemanda :: Html ()
paginaNovaDemanda = layoutBase "Nova Demanda" $ do
  h1_ "Nova Demanda de Processamento"
  formularioDemanda

formularioDemanda :: Html ()
formularioDemanda =
  form_ [ action_ "/submeter-demanda", method_ "post" ] $ do
      fieldset_ $ do
        legend_ (strong_ "Dados do Solicitante")
        div_ [class_ "grid"] $ do
          campoTexto "Nome completo" "usuarioNome" "Ex: Maria Silva" True
          campoTexto "Matrícula" "usuarioMatricula" "Ex: 987654" True
        label_ [for_ "usuarioEmail"] $ do
          "E-mail para notificação"
          input_
            [ type_ "email"
            , id_ "usuarioEmail"
            , name_ "usuarioEmail"
            , placeholder_ "maria.silva@mpf.mp.br"
            , makeAttribute "required" ""
            ]

      fieldset_ $ do
        legend_ (strong_ "Diretório e Configurações")
        div_ [class_ "grid"] $ do
          campoTexto "SP Número" "spNum" "Ex.: 3194" True
          campoTexto "SP Ano" "spAno" "Ex.: 2026" True
        campoTexto "Pasta a processar, dentro de Demandas (com o EvidenceCollection.ufdx)" "pastaEntrada"
          "Ex.: SP_2026_3194\\Celular_01" True
        p_ (small_ "Os resultados vão para Processados\\SP_<ano>_<número>.")
        div_ [class_ "grid"] $ do
          label_ [for_ "perfilIPED"] $ do
            "Perfil IPED"
            select_ [id_ "perfilIPED", name_ "perfilIPED"] $
              forM_ [minBound .. maxBound] $ \perfil ->
                option_ [value_ (codigoPerfil perfil)] (toHtml (rotuloPerfil perfil))

        campoCheckbox "Demanda Urgente (priorizar na fila de processamento)" "urgente" False

      button_ [type_ "submit"] "Enviar para Fila"

-- | Nome exibido no formulário: o nome do perfil com a inicial maiúscula
-- (ex.: "forensic" -> "Forensic").
rotuloPerfil :: IPEDProfile -> Text
rotuloPerfil perfil = T.toUpper (T.take 1 codigo) <> T.drop 1 codigo
  where
    codigo = codigoPerfil perfil
