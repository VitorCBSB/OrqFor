{-# LANGUAGE OverloadedStrings #-}

-- | Rotas HTTP da interface Web.
module Web.Rotas
  ( routes
  ) where

import Control.Concurrent.STM (atomically)
import Control.Monad (forM_)
import qualified Data.ByteString.Lazy as BL
import Data.Either (isLeft, rights)
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Lazy as TL
import Data.Time (getCurrentTime)
import Lucid (renderText)
import Network.HTTP.Types.Status (status200, status400, status404)
import Network.HTTP.Types.URI (renderSimpleQuery)
import System.Directory (doesFileExist)
import Text.Read (readMaybe)
import Web.Scotty
import Web.Estaticos (ArquivoEstatico (..), arquivosEstaticos)
import Web.Views.Demandas
import Web.Views.Workers (fragmentoWorkers)
import Web.Views.NovaDemanda
  (DadosFormulario (..), codificarConfirmacao, formularioVazio, linhaEntrada, paginaNovaDemanda)

import AppState (AppState (..), estadosWorkersConectadosSTM)
import Database (inserirDemandasDB, listarDemandasDB, listarWorkersDB)
import Domain.Pastas (caminhoDoResultado)
import Domain.Types
import Filtro
import LogsDemandas (caminhoLogsDemanda, nomeDownloadLogs)
import ValidacaoDemanda (Validacao (..), conflitoEmAndamento, validarNovasDemandas)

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
    html $ renderText (paginaNovaDemanda formularioVazio)

  -- Linha nova de pasta a processar, acrescentada pelo botão "+ Adicionar pasta"
  get "/fragmento-linha-entrada" $
    html $ renderText (linhaEntrada ("", []))

  -- Resposta vazia: o htmx troca a linha removida por nada
  get "/fragmento-vazio" $
    html ""

  -- Uma demanda por evidência encontrada nas pastas informadas, todas ou
  -- nenhuma, em dois passos: o primeiro envio mostra as evidências encontradas
  -- e pede confirmação; o envio confirmado cria as demandas, se as evidências
  -- continuarem as mesmas. Se algo for recusado, o formulário volta preenchido,
  -- com os motivos.
  post "/submeter-demanda" $ do
    dados <- lerFormulario
    parametros <- formParams
    let confirmou = isJust (lookup "confirmar" parametros)
        confirmadas = [ v | (k, v) <- parametros, k == "confirmada" ]
        mostrar codigo d = do
          status codigo
          html $ renderText (paginaNovaDemanda d)
    case interpretarFormulario dados of
      Left motivo -> mostrar status400 dados { dfErro = Just motivo }
      Right (solicitante, config, sp) -> do
        let pastas = map fst (dfEntradas dados)
        validacao <- liftIO $ validarNovasDemandas (stDb state) (stPastaCompartilhada state) sp pastas
        let marcado = dados { dfEntradas = zip pastas (map (either id (const [])) (vItens validacao)) }
            evidencias = concat (rights (vItens validacao))
            encontradas = [ (evidencia, caminhoDoResultado sp evidencia) | evidencia <- evidencias ]
        if any isLeft (vItens validacao)
          then mostrar status400 marcado { dfErro = Just "Nenhuma demanda foi criada. Corrija as pastas marcadas abaixo e envie de novo." }
          else if not confirmou || confirmadas /= map codificarConfirmacao encontradas
            then mostrar status200 marcado
              { dfEncontradas = encontradas
              , dfAvisos = vAvisos validacao
              , dfErro = if confirmou
                  then Just "As evidências encontradas mudaram desde a lista anterior (uma pasta ou a SP foi \
                            \alterada). Confira a lista atualizada e confirme de novo."
                  else Nothing
              }
            else do
              agora <- liftIO getCurrentTime
              gravadas <- liftIO $ inserirDemandasDB (stDb state) solicitante config (dfUrgente dados) sp
                            evidencias agora conflitoEmAndamento
              case gravadas of
                Left motivo -> mostrar status400 marcado { dfErro = Just ("Nenhuma demanda foi criada. " <> motivo) }
                Right _ -> redirect "/"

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

-- | Valores do formulário de nova demanda, como digitados. Pastas em branco são
-- descartadas. O navegador só envia o checkbox quando marcado.
lerFormulario :: ActionM DadosFormulario
lerFormulario = do
  parametros <- formParams
  let campo nome = maybe "" T.strip (lookup nome parametros)
  pure formularioVazio
    { dfNome = campo "usuarioNome"
    , dfMatricula = campo "usuarioMatricula"
    , dfEmail = campo "usuarioEmail"
    , dfPerfil = campo "perfilIPED"
    , dfSPNum = campo "spNum"
    , dfSPAno = campo "spAno"
    , dfUrgente = isJust (lookup "urgente" parametros)
    , dfEntradas = [ (T.strip v, []) | (k, v) <- parametros, k == "pastaEntrada", not (T.null (T.strip v)) ]
    }

-- | O que não depende das pastas: campos obrigatórios, SP e perfil.
interpretarFormulario :: DadosFormulario -> Either T.Text (Usuario, ConfigProcessamento, SolicitacaoPericial)
interpretarFormulario dados
  | any T.null [dfNome dados, dfMatricula dados, dfEmail dados] =
      Left "Preencha o nome, a matrícula e o e-mail do solicitante."
  | null (dfEntradas dados) = Left "Informe ao menos uma pasta a processar."
  | otherwise = do
      sp <- maybe (Left "Informe o número e o ano da SP só com algarismos (ex.: 3194 e 2026).") Right $
        SolicitacaoPericial <$> positivo (dfSPNum dados) <*> positivo (dfSPAno dados)
      perfil <- maybe (Left ("Perfil do IPED desconhecido: " <> dfPerfil dados)) Right (perfilDoCodigo (dfPerfil dados))
      pure ( Usuario
               { usuarioNome      = dfNome dados
               , usuarioMatricula = Matricula (dfMatricula dados)
               , usuarioEmail     = Email (dfEmail dados)
               }
           , ConfigProcessamento { perfilIPED = perfil }
           , sp )
  where
    positivo texto = case readMaybe (T.unpack texto) of
      Just n | n > 0 -> Just n
      _ -> Nothing


