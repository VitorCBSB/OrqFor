{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
-- As instâncias ToField/FromField dos tipos do domínio ficam aqui, e não junto
-- dos tipos no projeto shared, para que o worker não dependa de sqlite-simple.
{-# OPTIONS_GHC -Wno-orphans #-}

module Database
  ( DBPool
  , DemandaResumo (..)
  , ProximaDemanda (..)
  , inicializarBanco
  , inserirDemandasDB
  , listarDemandasDB
  , entradasEmAndamentoDaSPDB
  , WorkerCadastrado (..)
  , buscarCadastroWorkerDB
  , listarWorkersDB
  , listarWorkersAtivosDB
  , adicionarWorkerDB
  , definirAtivoWorkerDB
  , atualizarHeartbeatWorkerDB
  , buscarProximaDemandaFilaDB
  , atribuirDemandaWorkerDB
  , devolverDemandaParaFilaDB
  , DemandaEmExecucao (..)
  , listarDemandasEmExecucaoDB
  , marcarDemandaOrfaDB
  , atualizarEtapaDemandaDB
  , concluirDemandaDB
  , registrarFalhaDemandaDB
  , registrarLogsDemandaDB
  ) where

import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Monad (forM, when)
import Data.Aeson (eitherDecodeStrict, encode)
import qualified Data.ByteString.Lazy as BL
import Data.List (sortOn)
import Data.Maybe (catMaybes)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Data.Time (UTCTime)
import Database.SQLite.Simple
import Database.SQLite.Simple.FromField (FromField)
import Database.SQLite.Simple.FromRow (RowParser)
import Database.SQLite.Simple.ToField (ToField, toField)
import Domain.Types
import EstadoDemanda
import Filtro (FiltroDemandas (..), Situacao (..))
import Migracoes (aplicarMigracoes)
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory)

-- | Os newtypes do domínio são gravados e lidos como o valor que envolvem.
deriving newtype instance ToField DemandaId
deriving newtype instance FromField DemandaId
deriving newtype instance ToField WorkerId
deriving newtype instance FromField WorkerId
deriving newtype instance ToField Email
deriving newtype instance FromField Email
deriving newtype instance ToField Matricula
deriving newtype instance FromField Matricula
deriving newtype instance ToField CaminhoCompartilhado
deriving newtype instance FromField CaminhoCompartilhado

type DBPool = MVar Connection

-- | Tipo de leitura para exibir na tabela da interface Web (JOIN de demandas + usuarios + estados)
data DemandaResumo = DemandaResumo
  { drId            :: DemandaId
  , drUsuarioNome   :: Text
  , drMatricula     :: Matricula
  , drConfig        :: Either Text ConfigProcessamento
    -- ^ Left com o erro de decodificação, se o config_json estiver ilegível
  , drSPNum         :: Int
  , drSPAno         :: Int
  , drEntrada       :: CaminhoCompartilhado
    -- ^ Pasta com a extração (Demandas/...)
  , drUrgente       :: Bool
  , drEstadoCodigo  :: Text
  , drEstadoDesc    :: Text
  , drWorkerId      :: Maybe WorkerId
  , drMensagemErro  :: Maybe Text
  , drSubmetidaEm   :: UTCTime
  , drLogsRecebidos :: Bool
    -- ^ O pacote de logs já chegou (ver "LogsDemandas")
  } deriving (Show)

instance FromRow DemandaResumo where
  fromRow = do
    drId           <- field
    drUsuarioNome  <- field
    drMatricula    <- field
    cfgTexto       <- field :: RowParser Text
    drUrgente      <- field
    drSPNum        <- field
    drSPAno        <- field
    drEntrada      <- field
    drEstadoCodigo <- field
    drEstadoDesc   <- field
    drWorkerId     <- field
    drMensagemErro <- field
    drSubmetidaEm  <- field
    drLogsRecebidos <- field

    let drConfig = either (Left . T.pack) Right (decodificarConfig cfgTexto)

    pure DemandaResumo{..}

-- | Texto gravado na coluna @config_json@.
codificarConfig :: ConfigProcessamento -> Text
codificarConfig = decodeUtf8 . BL.toStrict . encode

-- | Lê a coluna @config_json@. Não há valor padrão: uma configuração ilegível é
-- um erro, porque processar a demanda com perfil ou opções diferentes dos
-- pedidos, sem ninguém perceber, é pior do que uma falha visível.
decodificarConfig :: Text -> Either String ConfigProcessamento
decodificarConfig = eitherDecodeStrict . encodeUtf8

-- | Helper para executar operações no SQLite com exclusão mútua segura entre threads
withDB :: DBPool -> (Connection -> IO a) -> IO a
withDB = withMVar

-- | Abre o arquivo SQLite, configura PRAGMAs e leva a estrutura à versão atual
-- (ver "Migracoes")
inicializarBanco :: FilePath -> IO DBPool
inicializarBanco caminhoDB = do
  createDirectoryIfMissing True (takeDirectory caminhoDB)
  conn <- open caminhoDB

  execute_ conn "PRAGMA journal_mode = WAL;"
  execute_ conn "PRAGMA synchronous = NORMAL;"
  execute_ conn "PRAGMA foreign_keys = ON;"
  execute_ conn "PRAGMA busy_timeout = 5000;"

  aplicarMigracoes caminhoDB conn
  verificarEstados conn
  newMVar conn

-- | Confere se a tabela @estados_processamento@ corresponde ao mapeamento de
-- "EstadoDemanda". Se não corresponder (ex.: uma migração mudou os estados e o código não),
-- a inicialização falha, em vez de o orquestrador gravar estados errados.
verificarEstados :: Connection -> IO ()
verificarEstados conn = do
  encontrados <- query_ conn "SELECT id, codigo FROM estados_processamento ORDER BY id;" :: IO [(Int, Text)]
  let esperados = sortOn fst [ (idEstado e, codigoEstado e) | e <- [minBound .. maxBound] ]
  when (encontrados /= esperados) $
    ioError $ userError $
      "A tabela estados_processamento não corresponde ao tipo EstadoDemanda. Esperado: "
        <> show esperados <> "; encontrado no banco: " <> show encontrados

-- | Condição @coluna IN (?, ?, ...)@ para uma lista de estados, com os parâmetros.
estadoEm :: Query -> [EstadoDemanda] -> (Query, [SQLData])
estadoEm coluna estados =
  ( coluna <> " IN (" <> Query (T.intercalate ", " (map (const "?") estados)) <> ")"
  , map toField estados )

-- | Insere/atualiza o solicitante e grava as novas demandas na fila, todas ou
-- nenhuma. Os conflitos com demandas em andamento da mesma SP (ver o último
-- parâmetro) são conferidos de novo dentro da transação: a validação do
-- formulário acontece antes, e dois envios simultâneos poderiam passar por ela.
inserirDemandasDB
  :: DBPool
  -> Usuario
  -> ConfigProcessamento
  -> Bool
  -> SolicitacaoPericial
  -> [CaminhoCompartilhado]
  -> UTCTime
  -> ([(DemandaId, CaminhoCompartilhado)] -> CaminhoCompartilhado -> Maybe Text)
  -> IO (Either Text [Demanda])
inserirDemandasDB pool usr@Usuario{..} cfg urgente sp entradas agora conflito = withDB pool $ \conn ->
  withTransaction conn $ do
    emAndamento <- entradasEmAndamento conn sp
    case [ motivo | entrada <- entradas, Just motivo <- [conflito emAndamento entrada] ] of
      motivo : _ -> pure (Left motivo)
      [] -> do
        -- Upsert do usuário solicitante
        execute conn
          "INSERT INTO usuarios (email, nome, matricula, criado_em, ultimo_acesso) \
          \VALUES (?, ?, ?, ?, ?) \
          \ON CONFLICT(email) DO UPDATE SET \
          \  nome = excluded.nome, \
          \  matricula = excluded.matricula, \
          \  ultimo_acesso = excluded.ultimo_acesso;"
          (usuarioEmail, usuarioNome, usuarioMatricula, agora, agora)

        fmap Right $ forM entradas $ \entrada -> do
          execute conn
            "INSERT INTO demandas \
            \  (usuario_email, estado_id, config_json, urgente, sp_numero, sp_ano, pasta_entrada, submetida_em) \
            \VALUES (?, ?, ?, ?, ?, ?, ?, ?);"
            ( usuarioEmail
            , EstadoNaFila
            , codificarConfig cfg
            , urgente
            , numero sp
            , ano sp
            , entrada
            , agora
            )
          novoId <- lastInsertRowId conn
          pure Demanda
            { demandaId          = DemandaId novoId
            , demandaSolicitante = usr
            , demandaConfig      = cfg
            , demandaSP          = sp
            , demandaEntrada     = entrada
            , demandaUrgente     = urgente
            , demandaCriadaEm    = agora
            }

-- | Lista as demandas que atendem ao filtro, das mais recentes para as mais
-- antigas, com os dados do usuário e a descrição do estado. Devolve o total de
-- demandas encontradas e no máximo 100 delas.
listarDemandasDB :: DBPool -> FiltroDemandas -> IO (Int, [DemandaResumo])
listarDemandasDB pool filtro = withDB pool $ \conn -> do
  let (clausulaWhere, parametros) = clausulaFiltro filtro
  contagem <- query conn
    ( "SELECT COUNT(*) \
      \FROM demandas d \
      \JOIN usuarios u ON u.email = d.usuario_email"
      <> clausulaWhere <> ";" )
    parametros
  linhas <- query conn
    ( "SELECT \
      \  d.id, u.nome, u.matricula, \
      \  d.config_json, d.urgente, d.sp_numero, d.sp_ano, d.pasta_entrada, e.codigo, e.descricao, d.worker_id, d.mensagem_erro, d.submetida_em, \
      \  d.logs_recebidos_em IS NOT NULL \
      \FROM demandas d \
      \JOIN usuarios u ON u.email = d.usuario_email \
      \JOIN estados_processamento e ON e.id = d.estado_id"
      <> clausulaWhere <>
      " ORDER BY d.id DESC \
      \LIMIT 100;" )
    parametros
  let total = case contagem of
        [Only n] -> n
        _        -> length linhas
  pure (total, linhas)

-- | Pastas de entrada das demandas da SP que estão na fila ou em execução. Os
-- resultados de uma demanda nova não podem cair na mesma pasta que os delas,
-- nem dentro dela (ver "ValidacaoDemanda").
entradasEmAndamentoDaSPDB :: DBPool -> SolicitacaoPericial -> IO [(DemandaId, CaminhoCompartilhado)]
entradasEmAndamentoDaSPDB pool sp = withDB pool $ \conn -> entradasEmAndamento conn sp

entradasEmAndamento :: Connection -> SolicitacaoPericial -> IO [(DemandaId, CaminhoCompartilhado)]
entradasEmAndamento conn sp = do
  let (condicao, parametrosEstado) = estadoEm "estado_id" estadosNaoConcluidos
  query conn
    ( "SELECT id, pasta_entrada FROM demandas WHERE sp_numero = ? AND sp_ano = ? AND " <> condicao <> ";" )
    ([toField (numero sp), toField (ano sp)] <> parametrosEstado)
-- | Monta o WHERE do filtro e os parâmetros correspondentes. Os valores digitados
-- pelo usuário entram sempre como parâmetros (?), nunca no texto do SQL.
clausulaFiltro :: FiltroDemandas -> (Query, [SQLData])
clausulaFiltro (FiltroDemandas busca situacao somenteUrgentes)
  | null condicoes = ("", [])
  | otherwise =
      ( Query (" WHERE " <> T.intercalate " AND " (map (fromQuery . fst) condicoes))
      , concatMap snd condicoes )
  where
    condicoes = catMaybes [condBusca, condSituacao, condUrgente]

    -- Nome, matrícula, "numero/ano" da SP ou pasta de entrada contendo o texto.
    -- '%' e '_' digitados são escapados para valerem como caracteres comuns no LIKE.
    condBusca
      | T.null busca = Nothing
      | otherwise =
          let padrao = toField ("%" <> escaparLike busca <> "%")
          in Just ( "(u.nome LIKE ? ESCAPE '\\' \
                    \OR u.matricula LIKE ? ESCAPE '\\' \
                    \OR (d.sp_numero || '/' || d.sp_ano) LIKE ? ESCAPE '\\' \
                    \OR d.pasta_entrada LIKE ? ESCAPE '\\')"
                  , [padrao, padrao, padrao, padrao] )

    condSituacao = estadoEm "d.estado_id" <$> case situacao of
      Todas        -> Nothing
      EmAndamento  -> Just estadosNaoConcluidos
      Enfileiradas -> Just [EstadoNaFila]
      Concluidas   -> Just [EstadoFinalizado]
      ComErro      -> Just [EstadoErro]

    condUrgente
      | somenteUrgentes = Just ("d.urgente = 1", [])
      | otherwise       = Nothing

-- | Escapa '\', '%' e '_' para que valham como caracteres comuns num LIKE com
-- @ESCAPE '\'@.
escaparLike :: Text -> Text
escaparLike = T.concatMap $ \c ->
  if c `elem` ("\\%_" :: String) then T.pack ['\\', c] else T.singleton c


-- | Worker cadastrado na tabela @workers@.
data WorkerCadastrado = WorkerCadastrado
  { wcId            :: WorkerId
  , wcAtivo         :: Bool
    -- ^ Só workers ativos recebem demandas novas
  , wcUltimoContato :: Maybe UTCTime
  } deriving (Show)

instance FromRow WorkerCadastrado where
  fromRow = WorkerCadastrado <$> field <*> field <*> field

-- | Nothing se o worker não está cadastrado; senão, se está ativo.
buscarCadastroWorkerDB :: DBPool -> WorkerId -> IO (Maybe Bool)
buscarCadastroWorkerDB pool wid = withDB pool $ \conn -> do
  rows <- query conn "SELECT ativa FROM workers WHERE id = ?;" (Only wid)
  pure $ case rows of
    [Only ativo] -> Just ativo
    _ -> Nothing

listarWorkersDB :: DBPool -> IO [WorkerCadastrado]
listarWorkersDB pool = withDB pool $ \conn ->
  query_ conn "SELECT id, ativa, ultimo_heartbeat FROM workers ORDER BY id;"

listarWorkersAtivosDB :: DBPool -> IO (Set WorkerId)
listarWorkersAtivosDB pool = withDB pool $ \conn ->
  Set.fromList . map fromOnly <$> query_ conn "SELECT id FROM workers WHERE ativa = 1;"

-- | Cadastra um worker já ativo. False se já existia um com o mesmo id.
adicionarWorkerDB :: DBPool -> WorkerId -> IO Bool
adicionarWorkerDB pool wid = withDB pool $ \conn -> do
  execute conn "INSERT OR IGNORE INTO workers (id, ativa) VALUES (?, 1);" (Only wid)
  (> 0) <$> changes conn

-- | Ativa ou desativa um worker. False se o worker não está cadastrado.
definirAtivoWorkerDB :: DBPool -> WorkerId -> Bool -> IO Bool
definirAtivoWorkerDB pool wid ativo = withDB pool $ \conn -> do
  execute conn "UPDATE workers SET ativa = ? WHERE id = ?;" (ativo, wid)
  (> 0) <$> changes conn

-- | Atualiza o timestamp de último contato do worker
atualizarHeartbeatWorkerDB :: DBPool -> WorkerId -> UTCTime -> IO ()
atualizarHeartbeatWorkerDB pool wid agora = withDB pool $ \conn ->
  execute conn
    "UPDATE workers SET ultimo_heartbeat = ? WHERE id = ?;"
    (agora, wid)

-- | Resultado da busca pela próxima demanda da fila.
data ProximaDemanda
  = ProximaDemanda Demanda
  | ConfigIlegivel DemandaId Text
    -- ^ O config_json gravado não pôde ser lido (com o erro de decodificação).
    -- A demanda não pode ser processada sem saber o perfil e as opções pedidas.

-- | Priorize urgentes na fila (urgente = 1 primeiro, depois ordem de chegada por id)
buscarProximaDemandaFilaDB :: DBPool -> IO (Maybe ProximaDemanda)
buscarProximaDemandaFilaDB pool = withDB pool $ \conn -> do
  rows <- query conn
    "SELECT d.id, u.nome, u.matricula, u.email, d.config_json, d.urgente, d.sp_numero, d.sp_ano, d.submetida_em, \
    \  d.pasta_entrada \
    \FROM demandas d \
    \JOIN usuarios u ON u.email = d.usuario_email \
    \WHERE d.estado_id = ? \
    \ORDER BY d.urgente DESC, d.id ASC \
    \LIMIT 1;"
    (Only EstadoNaFila)
  pure $ case rows of
    [(did, unome, umat, uemail, cfgTxt, urg, spNum, spAno, subEm) :. Only entrada] -> Just $
      case decodificarConfig cfgTxt of
        Left erro -> ConfigIlegivel did (T.pack erro)
        Right cfg -> ProximaDemanda Demanda
          { demandaId          = did
          , demandaSolicitante = Usuario unome umat uemail
          , demandaConfig      = cfg
          , demandaSP          = SolicitacaoPericial spNum spAno
          , demandaEntrada     = entrada
          , demandaUrgente     = urg
          , demandaCriadaEm    = subEm
          }
    _ -> Nothing

-- | Marca a demanda como alocada (INICIALIZANDO) e registra o worker
atribuirDemandaWorkerDB :: DBPool -> DemandaId -> WorkerId -> UTCTime -> IO ()
atribuirDemandaWorkerDB pool did wid agora = withDB pool $ \conn ->
  execute conn
    "UPDATE demandas SET worker_id = ?, estado_id = ?, iniciada_em = ? WHERE id = ?;"
    (wid, EstadoInicializando, agora, did)

-- | Desfaz a atribuição de uma demanda que não foi executada (o envio ao worker
-- falhou, ou o worker a recusou), devolvendo-a para NA_FILA. Só age se ela
-- ainda estiver em execução e atribuída a esse worker: assim uma recusa
-- reenviada depois de uma reconexão não tira a demanda de outro worker que já
-- a tenha recebido, nem desfaz um resultado.
devolverDemandaParaFilaDB :: DBPool -> DemandaId -> WorkerId -> IO ()
devolverDemandaParaFilaDB pool did wid = withDB pool $ \conn -> do
  let (condicao, parametrosEstado) = estadoEm "estado_id" estadosEmExecucao
  execute conn
    ( "UPDATE demandas SET worker_id = NULL, estado_id = ?, iniciada_em = NULL \
      \WHERE id = ? AND worker_id = ? AND " <> condicao <> ";" )
    ([toField EstadoNaFila, toField did, toField wid] <> parametrosEstado)

-- | Demanda em execução com o worker atribuído e o último heartbeat desse worker.
data DemandaEmExecucao = DemandaEmExecucao
  { deDemanda         :: DemandaId
  , deWorker          :: WorkerId
  , deUltimoHeartbeat :: Maybe UTCTime
  } deriving (Show, Eq)

instance FromRow DemandaEmExecucao where
  fromRow = DemandaEmExecucao <$> field <*> field <*> field

-- | Demandas em execução ('estadosEmExecucao').
listarDemandasEmExecucaoDB :: DBPool -> IO [DemandaEmExecucao]
listarDemandasEmExecucaoDB pool = withDB pool $ \conn -> do
  let (condicao, parametros) = estadoEm "d.estado_id" estadosEmExecucao
  query conn
    ( "SELECT d.id, d.worker_id, w.ultimo_heartbeat \
      \FROM demandas d \
      \JOIN workers w ON w.id = d.worker_id \
      \WHERE " <> condicao <> ";" )
    parametros

-- | Marca como ERRO uma demanda órfã (o worker perdeu a demanda ou sumiu).
-- Só age se ela ainda estiver em execução, para não sobrescrever um resultado
-- que tenha chegado nesse meio-tempo.
marcarDemandaOrfaDB :: DBPool -> DemandaId -> Text -> UTCTime -> IO ()
marcarDemandaOrfaDB pool did motivo agora = withDB pool $ \conn -> do
  let (condicao, parametrosEstado) = estadoEm "estado_id" estadosEmExecucao
  execute conn
    ( "UPDATE demandas SET estado_id = ?, mensagem_erro = ?, concluida_em = ? \
      \WHERE id = ? AND " <> condicao <> ";" )
    ([toField EstadoErro, toField motivo, toField agora, toField did] <> parametrosEstado)

-- | Atualiza a etapa atual da demanda no banco. Só age se ela ainda estiver em
-- execução: uma atualização que chegue atrasada, depois de a demanda ter sido
-- finalizada ou marcada como órfã, não a faz voltar a "em execução".
-- Devolve False se a atualização foi ignorada.
atualizarEtapaDemandaDB :: DBPool -> DemandaId -> EtapaProcessamento -> IO Bool
atualizarEtapaDemandaDB pool did etapa = withDB pool $ \conn -> do
  let (condicao, parametrosEstado) = estadoEm "estado_id" estadosEmExecucao
  execute conn
    ( "UPDATE demandas SET estado_id = ? WHERE id = ? AND " <> condicao <> ";" )
    ([toField (estadoDaEtapa etapa), toField did] <> parametrosEstado)
  (> 0) <$> changes conn

-- | Marca a demanda como FINALIZADO, com o caminho da saída.
concluirDemandaDB :: DBPool -> DemandaId -> CaminhoCompartilhado -> UTCTime -> IO ()
concluirDemandaDB pool did saida agora =
  gravarFimDemanda pool did EstadoFinalizado (Just saida) Nothing agora

-- | Registra que o pacote de logs da demanda chegou. False se a demanda não existe.
registrarLogsDemandaDB :: DBPool -> DemandaId -> UTCTime -> IO Bool
registrarLogsDemandaDB pool did agora = withDB pool $ \conn -> do
  execute conn "UPDATE demandas SET logs_recebidos_em = ? WHERE id = ?;" (agora, did)
  (> 0) <$> changes conn

-- | Marca a demanda como ERRO, com o motivo informado pelo worker.
registrarFalhaDemandaDB :: DBPool -> DemandaId -> Text -> UTCTime -> IO ()
registrarFalhaDemandaDB pool did motivo agora =
  gravarFimDemanda pool did EstadoErro Nothing (Just motivo) agora

gravarFimDemanda
  :: DBPool
  -> DemandaId
  -> EstadoDemanda
  -> Maybe CaminhoCompartilhado
  -> Maybe Text
  -> UTCTime
  -> IO ()
gravarFimDemanda pool did estado saida erro agora = withDB pool $ \conn ->
  execute conn
    "UPDATE demandas SET estado_id = ?, caminho_saida = ?, mensagem_erro = ?, concluida_em = ? WHERE id = ?;"
    (estado, saida, erro, agora, did)
