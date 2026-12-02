{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

-- | CSS e JavaScript da interface, embutidos no executável. Assim a interface
-- funciona sem acesso à internet e não depende de CDN.
--
-- Para atualizar uma biblioteca: baixe o arquivo novo para @static/@ com a
-- versão no nome, troque aqui o arquivo e o endereço e apague o arquivo antigo.
-- A versão no endereço faz o navegador buscar o arquivo novo em vez de usar o
-- do cache.
module Web.Estaticos
  ( ArquivoEstatico (..)
  , picoCss
  , htmxJs
  , arquivosEstaticos
  ) where

import Data.ByteString (ByteString)
import Data.FileEmbed (embedFile, makeRelativeToProject)
import Data.Text (Text)

data ArquivoEstatico = ArquivoEstatico
  { aeEndereco :: Text
  , aeTipo     :: Text
    -- ^ Content-Type
  , aeConteudo :: ByteString
  }

-- | Pico CSS (licença MIT), https://picocss.com
picoCss :: ArquivoEstatico
picoCss = ArquivoEstatico "/static/pico-2.1.1.min.css" "text/css; charset=utf-8"
  $(makeRelativeToProject "static/pico-2.1.1.min.css" >>= embedFile)

-- | htmx (licença Zero-Clause BSD), https://htmx.org
htmxJs :: ArquivoEstatico
htmxJs = ArquivoEstatico "/static/htmx-2.0.4.min.js" "text/javascript; charset=utf-8"
  $(makeRelativeToProject "static/htmx-2.0.4.min.js" >>= embedFile)

arquivosEstaticos :: [ArquivoEstatico]
arquivosEstaticos = [picoCss, htmxJs]
