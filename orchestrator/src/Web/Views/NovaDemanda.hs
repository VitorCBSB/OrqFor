{-# LANGUAGE OverloadedStrings #-}

-- | Formulário de nova demanda: uma SP, com uma ou mais pastas em que as
-- evidências são procuradas (cada evidência encontrada vira uma demanda; ver
-- "ValidacaoDemanda"). O envio tem dois passos: o primeiro mostra o que foi
-- encontrado e pede confirmação; o segundo cria as demandas. Quando o envio é
-- recusado, o formulário volta preenchido, com os motivos ao lado de cada pasta.
module Web.Views.NovaDemanda
  ( DadosFormulario (..)
  , formularioVazio
  , paginaNovaDemanda
  , linhaEntrada
  , codificarConfirmacao
  ) where

import Control.Monad (forM_, unless, when)
import Data.Text (Text)
import qualified Data.Text as T
import Lucid
import Lucid.Base (makeAttribute)

import Domain.Pastas (TipoEvidencia (..), relativoAEntradas, tipoDaEntrada)
import Domain.Types (CaminhoCompartilhado (..), IPEDProfile (IPEDDefault), codigoPerfil)
import Web.Views.Layout (campoCheckbox, campoTexto, corErro, layoutBase)

-- | Valores do formulário, como digitados.
data DadosFormulario = DadosFormulario
  { dfNome        :: Text
  , dfMatricula   :: Text
  , dfEmail       :: Text
  , dfPerfil      :: Text
    -- ^ Nome do perfil ('codigoPerfil')
  , dfSPNum       :: Text
  , dfSPAno       :: Text
  , dfUrgente     :: Bool
  , dfEntradas    :: [(Text, [Text])]
    -- ^ Cada pasta informada, com os motivos da recusa, se houver
  , dfEncontradas :: [(CaminhoCompartilhado, CaminhoCompartilhado)]
    -- ^ As evidências encontradas, com a pasta de resultados de cada uma, à
    -- espera da confirmação do perito. Vazia fora desse passo.
  , dfErro        :: Maybe Text
    -- ^ Problema do envio como um todo
  , dfAvisos      :: [Text]
    -- ^ Problemas que não impedem o envio, mostrados junto da confirmação
  }

formularioVazio :: DadosFormulario
formularioVazio = DadosFormulario
  { dfNome = "", dfMatricula = "", dfEmail = "", dfPerfil = codigoPerfil IPEDDefault
  , dfSPNum = "", dfSPAno = "", dfUrgente = False, dfEntradas = [], dfEncontradas = []
  , dfErro = Nothing, dfAvisos = [] }

-- | Valor do campo escondido que registra cada demanda mostrada na
-- confirmação. Na volta, as demandas só são criadas se a lista continuar a
-- mesma: se uma pasta ou a SP tiver mudado, o perito confirma de novo. O texto
-- só é comparado, nunca desmontado.
codificarConfirmacao :: (CaminhoCompartilhado, CaminhoCompartilhado) -> Text
codificarConfirmacao (evidencia, resultado) = unCaminho evidencia <> " => " <> unCaminho resultado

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
      p_ $ small_ "Cada pasta fica dentro de Demandas. Nela e nas subpastas, cada arquivo .ufdx (extração do \
                  \Cellebrite, processada pelo PA e pelo IPED) ou .E01 (imagem, processada só pelo IPED) vira \
                  \uma demanda. Uma pasta com uma evidência não é percorrida mais a fundo, e cada pasta pode ter \
                  \uma só evidência. Os resultados vão para Processados\\SP_<ano>_<número>\\<o caminho da pasta \
                  \da evidência>. Antes de criar as demandas, a lista do que foi encontrado é mostrada para \
                  \confirmação."
      div_ [id_ "entradas"] $
        mapM_ linhaEntrada (if null (dfEntradas dados) then [("", [])] else dfEntradas dados)
      button_ [ type_ "button", class_ "secondary outline"
              , makeAttribute "hx-get" "/fragmento-linha-entrada"
              , makeAttribute "hx-target" "#entradas"
              , makeAttribute "hx-swap" "beforeend"
              ] "+ Adicionar pasta"

    let aConfirmar = not (null (dfEncontradas dados))
    when aConfirmar (confirmacao dados)

    button_ ([type_ "submit"] <> [class_ "secondary" | aConfirmar])
      (if aConfirmar then "Procurar de novo" else "Procurar evidências")

-- | O que será criado, à espera da confirmação. Vem antes do botão de procurar
-- de novo, para que Enter num campo confirme.
confirmacao :: DadosFormulario -> Html ()
confirmacao dados =
  article_ $ do
    p_ (strong_ (toHtml (contagem (length (dfEncontradas dados)))))
    table_ $ do
      thead_ $ tr_ $ do
        th_ "Evidência"
        th_ "Processamento"
        th_ "Resultados em"
      tbody_ $ forM_ (dfEncontradas dados) $ \(evidencia, resultado) -> tr_ $ do
        td_ (toHtml (unCaminho (relativoAEntradas evidencia)))
        td_ (toHtml (processamento evidencia))
        td_ (toHtml (unCaminho resultado))
    forM_ (dfEncontradas dados) $ \par ->
      input_ [type_ "hidden", name_ "confirmada", value_ (codificarConfirmacao par)]
    unless (null (dfAvisos dados)) $ do
      p_ (strong_ "Atenção:")
      ul_ (mapM_ (li_ . toHtml) (dfAvisos dados))
    p_ "Se a lista estiver correta, confirme. Se mudar alguma pasta ou a SP, procure de novo para ver a lista \
       \atualizada."
    button_ [type_ "submit", name_ "confirmar", value_ "1"] "Confirmar e enviar para a fila"
  where
    contagem :: Int -> Text
    contagem 1 = "1 evidência encontrada; será criada 1 demanda:"
    contagem n = T.pack (show n) <> " evidências encontradas; serão criadas " <> T.pack (show n) <> " demandas:"
    processamento evidencia = case tipoDaEntrada evidencia of
      Just ExtracaoCellebrite -> "PA e IPED" :: Text
      Just ImagemE01 -> "Só IPED"
      Nothing -> "-"

-- | Uma pasta a processar, com o botão de remover e os motivos da recusa, se
-- houver. Também é a linha que "+ Adicionar pasta" acrescenta.
linhaEntrada :: (Text, [Text]) -> Html ()
linhaEntrada (valor, erros) =
  div_ [class_ "linha-entrada"] $ do
    div_ [role_ "group"] $ do
      input_ ([ type_ "text", name_ "pastaEntrada", value_ valor
              , placeholder_ "Ex.: Operacao_X"
              , makeAttribute "aria-label" "Pasta a processar"
              , makeAttribute "required" ""
              ] <> [makeAttribute "aria-invalid" "true" | not (null erros)])
      button_ [ type_ "button", class_ "secondary outline", title_ "Remover esta pasta"
              , makeAttribute "hx-get" "/fragmento-vazio"
              , makeAttribute "hx-target" "closest .linha-entrada"
              , makeAttribute "hx-swap" "outerHTML"
              ] "Remover"
    forM_ erros $ \motivo ->
      p_ [style_ "margin-top: -0.5rem;"] (small_ [style_ corErro] (toHtml motivo))

-- | Nome exibido no formulário: o nome do perfil com a inicial maiúscula
-- (ex.: "forensic" -> "Forensic").
rotuloPerfil :: IPEDProfile -> Text
rotuloPerfil perfil = T.toUpper (T.take 1 codigo) <> T.drop 1 codigo
  where
    codigo = codigoPerfil perfil
