{-# LANGUAGE OverloadedStrings #-}

-- | Formulário de nova demanda: uma SP, com uma ou mais pastas a processar (cada
-- pasta vira uma demanda). Quando o envio é recusado, o formulário volta
-- preenchido, com o motivo de cada pasta recusada ao lado dela.
module Web.Views.NovaDemanda
  ( DadosFormulario (..)
  , formularioVazio
  , paginaNovaDemanda
  , linhaEntrada
  ) where

import Control.Monad (forM_, unless)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import Lucid
import Lucid.Base (makeAttribute)

import Domain.Types (IPEDProfile (IPEDDefault), codigoPerfil)
import Web.Views.Layout (campoCheckbox, campoTexto, corErro, layoutBase)

-- | Valores do formulário, como digitados.
data DadosFormulario = DadosFormulario
  { dfNome      :: Text
  , dfMatricula :: Text
  , dfEmail     :: Text
  , dfPerfil    :: Text
    -- ^ Nome do perfil ('codigoPerfil')
  , dfSPNum     :: Text
  , dfSPAno     :: Text
  , dfUrgente   :: Bool
  , dfEntradas  :: [(Text, Maybe Text)]
    -- ^ Cada pasta a processar, com o motivo da recusa, se houver
  , dfErro      :: Maybe Text
    -- ^ Problema do envio como um todo
  , dfAvisos    :: [Text]
    -- ^ Problemas que não impedem o envio; o perito pode enviar mesmo assim
  }

formularioVazio :: DadosFormulario
formularioVazio = DadosFormulario
  { dfNome = "", dfMatricula = "", dfEmail = "", dfPerfil = codigoPerfil IPEDDefault
  , dfSPNum = "", dfSPAno = "", dfUrgente = False, dfEntradas = [], dfErro = Nothing, dfAvisos = [] }

paginaNovaDemanda :: DadosFormulario -> Html ()
paginaNovaDemanda dados = layoutBase "Nova Demanda" $ do
  h1_ "Nova Demanda de Processamento"
  forM_ (dfErro dados) $ \motivo ->
    p_ [style_ corErro] (strong_ (toHtml motivo))
  formulario dados

formulario :: DadosFormulario -> Html ()
formulario dados =
  form_ [action_ "/submeter-demanda", method_ "post"] $ do
    fieldset_ $ do
      legend_ (strong_ "Dados do Solicitante")
      div_ [class_ "grid"] $ do
        campoTexto "Nome completo" "usuarioNome" "text" "Ex.: Maria Silva" (dfNome dados) True
        campoTexto "Matrícula" "usuarioMatricula" "text" "Ex.: 987654" (dfMatricula dados) True
      campoTexto "E-mail para notificação" "usuarioEmail" "email" "maria.silva@mpf.mp.br" (dfEmail dados) True

    fieldset_ $ do
      legend_ (strong_ "Solicitação Pericial e Configurações")
      div_ [class_ "grid"] $ do
        campoTexto "SP Número" "spNum" "text" "Ex.: 3194" (dfSPNum dados) True
        campoTexto "SP Ano" "spAno" "text" "Ex.: 2026" (dfSPAno dados) True
      label_ [for_ "perfilIPED"] $ do
        "Perfil IPED"
        select_ [id_ "perfilIPED", name_ "perfilIPED"] $
          forM_ [minBound .. maxBound] $ \perfil ->
            option_ ([value_ (codigoPerfil perfil)] <> [selected_ "" | codigoPerfil perfil == dfPerfil dados])
              (toHtml (rotuloPerfil perfil))
      campoCheckbox "Demanda Urgente (priorizar na fila de processamento)" "urgente" (dfUrgente dados)

    fieldset_ $ do
      legend_ (strong_ "Pastas a Processar")
      p_ $ small_ "Cada pasta fica dentro de Demandas, tem o EvidenceCollection.ufdx de um dispositivo e vira \
                  \uma demanda. Os resultados vão para Processados\\SP_<ano>_<número>\\<o mesmo caminho>."
      div_ [id_ "entradas"] $
        mapM_ linhaEntrada (if null (dfEntradas dados) then [("", Nothing)] else dfEntradas dados)
      button_ [ type_ "button", class_ "secondary outline"
              , makeAttribute "hx-get" "/fragmento-linha-entrada"
              , makeAttribute "hx-target" "#entradas"
              , makeAttribute "hx-swap" "beforeend"
              ] "+ Adicionar pasta"

    unless (null (dfAvisos dados)) $
      article_ $ do
        p_ (strong_ "Atenção:")
        ul_ (mapM_ (li_ . toHtml) (dfAvisos dados))
        p_ "Se quiser manter os caminhos assim, envie mesmo assim."
        button_ [type_ "submit", name_ "ignorarAvisos", value_ "1", class_ "secondary"] "Enviar mesmo assim"

    button_ [type_ "submit"] "Enviar para Fila"

-- | Uma pasta a processar, com o botão de remover e o motivo da recusa, se
-- houver. Também é a linha que "+ Adicionar pasta" acrescenta.
linhaEntrada :: (Text, Maybe Text) -> Html ()
linhaEntrada (valor, erro) =
  div_ [class_ "linha-entrada"] $ do
    div_ [role_ "group"] $ do
      input_ ([ type_ "text", name_ "pastaEntrada", value_ valor
              , placeholder_ "Ex.: Celular_01"
              , makeAttribute "aria-label" "Pasta a processar"
              , makeAttribute "required" ""
              ] <> [makeAttribute "aria-invalid" "true" | isJust erro])
      button_ [ type_ "button", class_ "secondary outline", title_ "Remover esta pasta"
              , makeAttribute "hx-get" "/fragmento-vazio"
              , makeAttribute "hx-target" "closest .linha-entrada"
              , makeAttribute "hx-swap" "outerHTML"
              ] "Remover"
    forM_ erro $ \motivo ->
      p_ [style_ "margin-top: -0.5rem;"] (small_ [style_ corErro] (toHtml motivo))

-- | Nome exibido no formulário: o nome do perfil com a inicial maiúscula
-- (ex.: "forensic" -> "Forensic").
rotuloPerfil :: IPEDProfile -> Text
rotuloPerfil perfil = T.toUpper (T.take 1 codigo) <> T.drop 1 codigo
  where
    codigo = codigoPerfil perfil
