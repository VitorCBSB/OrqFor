{-# LANGUAGE OverloadedStrings #-}

module Web.Views.Layout
  ( layoutBase
  , campoTexto
  , campoCheckbox
  , corErro
  , formatarHoraBrasilia
  ) where

import Data.Text (Text, pack)
import Data.Time (UTCTime, defaultTimeLocale, formatTime, minutesToTimeZone, utcToLocalTime)
import Lucid
import Lucid.Base (makeAttribute)

import Web.Estaticos (ArquivoEstatico (..), htmxJs, picoCss)

-- | Moldura HTML compartilhada por todas as páginas
layoutBase :: Text -> Html () -> Html ()
layoutBase titulo conteudo = doctypehtml_ $ do
  head_ $ do
    meta_ [charset_ "utf-8"]
    meta_ [name_ "viewport", content_ "width=device-width, initial-scale=1"]
    title_ (toHtml titulo)
    -- Servidos pelo próprio orquestrador (ver "Web.Estaticos")
    link_ [rel_ "stylesheet", href_ (aeEndereco picoCss)]
    script_ [src_ (aeEndereco htmxJs)] ("" :: Text)
  body_ $
    main_ [class_ "container"] conteudo

-- | Helper para inputs de texto com rótulo. O tipo é o do atributo HTML
-- (ex.: "text", "email"); o valor preenche o campo (ex.: quando um formulário
-- recusado volta com o que foi digitado).
campoTexto :: Text -> Text -> Text -> Text -> Text -> Bool -> Html ()
campoTexto rotulo nomeCampo tipo dica valor obrigatorio =
  label_ [for_ nomeCampo] $ do
    toHtml rotulo
    input_ $
      [ type_ tipo
      , id_ nomeCampo
      , name_ nomeCampo
      , placeholder_ dica
      , value_ valor
      ] <> [makeAttribute "required" "" | obrigatorio]

-- | Helper para checkboxes
campoCheckbox :: Text -> Text -> Bool -> Html ()
campoCheckbox rotulo nomeCampo marcadoPadrao =
  label_ [for_ nomeCampo] $ do
    input_ $
      [ type_ "checkbox"
      , id_ nomeCampo
      , name_ nomeCampo
      , value_ "true"
      ] <> [makeAttribute "checked" "" | marcadoPadrao]
    toHtml (" " <> rotulo)

-- | Cor dos avisos de erro e de indisponibilidade
corErro :: Text
corErro = "color: #c62828"

formatarHoraBrasilia :: UTCTime -> Text
formatarHoraBrasilia utc =
  let fusoBrasilia = minutesToTimeZone (-180) -- GMT-3
      local = utcToLocalTime fusoBrasilia utc
  in pack (formatTime defaultTimeLocale "%d/%m/%Y %H:%M" local)
