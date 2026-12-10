{-# LANGUAGE OverloadedStrings #-}

-- | Rotas HTTP da interface Web.
module Web.Rotas
  ( routes
  ) where

import Control.Concurrent.STM (atomically)
import Control.Monad (forM_)
import qualified Data.ByteString.Lazy as BL
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Lazy as TL
import Data.Time (getCurrentTime)
import Lucid (renderText)
import Network.HTTP.Types.Status (status400, status404)
import Network.HTTP.Types.URI (renderSimpleQuery)
import System.Directory (doesFileExist)
import Web.Scotty
import Web.Estaticos (ArquivoEstatico (..), arquivosEstaticos)
import Web.Views.Demandas
import Web.Views.Workers (fragmentoWorkers)
import Web.Views.NovaDemanda (paginaNovaDemanda)

import AppState (AppState (..), estadosWorkersConectadosSTM)
import Database (inserirDemandaDB, listarDemandasDB, listarWorkersDB)
import Domain.Types
import Filtro
import LogsDemandas (caminhoLogsDemanda, nomeDownloadLogs)
import ValidacaoDemanda (validarNovaDemanda)

routes :: AppState -> ScottyM ()
routes state = do
  get "/" $ do
    filtro <- lerFiltro
    resultado <- liftIO $ listarDemandasDB (stDb state) filtro
    workers <- liftIO dadosWorkers
    html $ renderText (paginaDemandas filtro resultado workers)

  -- Fragmento do painel das máquinas, atualizado pelo htmx em "/"
  get "/fragmento-workers" $ do
    (workers, conectados) <- liftIO dadosWorkers
    html $ renderText (fragmentoWorkers workers conectados)

  -- CSS e JavaScript embutidos. O nome de cada arquivo tem a versão, então o
  -- conteúdo de um endereço nunca muda e o navegador pode guardá-lo sem prazo.
  forM_ arquivosEstaticos $ \arquivo ->
    get (literal (T.unpack (aeEndereco arquivo))) $ do
      setHeader "Content-Type" (TL.fromStrict (aeTipo arquivo))
      setHeader "Cache-Control" "public, max-age=31536000, immutable"
      raw (BL.fromStrict (aeConteudo arquivo))

  -- Fragmento HTML da lista de demandas, consumido pelo htmx em "/" (polling e
  -- barra de filtros). O cabeçalho HX-Replace-Url atualiza o endereço da página
  -- com os filtros atuais, sem criar entradas no histórico do navegador.
  get "/fragmento-demandas" $ do
    filtro <- lerFiltro
    resultado <- liftIO $ listarDemandasDB (stDb state) filtro
    setHeader "HX-Replace-Url" (TL.fromStrict (urlDaPagina filtro))
    html $ renderText (fragmentoListaDemandas filtro resultado)

  -- Pacote de logs da demanda, enviado pelo worker (ver "LogsDemandas")
  get "/demandas/:id/logs.zip" $ do
    did <- DemandaId . fromInteger <$> pathParam "id"
    let arquivo = caminhoLogsDemanda (stDirLogsDemandas state) did
    existe <- liftIO (doesFileExist arquivo)
    if existe
      then do
        setHeader "Content-Type" "application/zip"
        setHeader "Content-Disposition"
          ("attachment; filename=\"" <> TL.pack (nomeDownloadLogs did) <> "\"")
        file arquivo
      else do
        status status404
        text "Os logs desta demanda ainda não foram recebidos."

  get "/nova-demanda" $
    html $ renderText paginaNovaDemanda

  post "/submeter-demanda" $ do
    nome      <- formParam "usuarioNome"
    matricula <- formParam "usuarioMatricula"
    email     <- formParam "usuarioEmail"
    perfil    <- formParam "perfilIPED"
    spNum     <- formParam "spNum"
    spAno     <- formParam "spAno"
    urgente   <- lerCheckbox "urgente"
    entradaDigitada <- formParam "pastaEntrada"

    let solicitante = Usuario
          { usuarioNome      = T.strip nome
          , usuarioMatricula = Matricula (T.strip matricula)
          , usuarioEmail     = Email (T.strip email)
          }

    case perfilDoCodigo (T.strip perfil) of
      Nothing -> do
        status status400
        text ("Perfil do IPED desconhecido: " <> TL.fromStrict perfil)
      Just perfilEscolhido -> do
        let config = ConfigProcessamento { perfilIPED = perfilEscolhido }
            sp = SolicitacaoPericial spNum spAno
        validacao <- liftIO $ validarNovaDemanda (stDb state) (stPastaCompartilhada state) sp entradaDigitada
        case validacao of
          Left motivo -> do
            status status400
            text (TL.fromStrict motivo)
          Right entrada -> do
            agora <- liftIO getCurrentTime
            _ <- liftIO $ inserirDemandaDB (stDb state) solicitante config urgente sp entrada agora
            redirect "/"

  where
    dadosWorkers = (,) <$> listarWorkersDB (stDb state) <*> atomically (estadosWorkersConectadosSTM state)

-- | Lê os filtros da URL. Valores ausentes ou desconhecidos viram o padrão.
lerFiltro :: ActionM FiltroDemandas
lerFiltro = do
  busca    <- fromMaybe "" <$> queryParamMaybe "busca"
  situacao <- maybe Todas situacaoDoCodigo <$> queryParamMaybe "situacao"
  -- O navegador só envia o checkbox quando marcado
  urgentes <- isJust <$> (queryParamMaybe "urgentes" :: ActionM (Maybe T.Text))
  pure (FiltroDemandas (T.strip busca) situacao urgentes)

-- | Endereço da página inicial com os filtros, ex.: @/?busca=3194&situacao=erro@
urlDaPagina :: FiltroDemandas -> T.Text
urlDaPagina filtro =
  "/" <> TE.decodeUtf8 (renderSimpleQuery True
    [ (TE.encodeUtf8 k, TE.encodeUtf8 v) | (k, v) <- parametrosDoFiltro filtro ])

-- | Lê um checkbox enviado via POST (navegadores omitem campos desmarcados)
lerCheckbox :: T.Text -> ActionM Bool
lerCheckbox nome = isJust . lookup nome <$> formParams

