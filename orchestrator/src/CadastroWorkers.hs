{-# LANGUAGE OverloadedStrings #-}

-- | Cadastro dos workers pela linha de comando (@orchestrator worker ...@).
--
-- Só workers cadastrados conseguem se conectar, e só os ativos recebem demandas
-- novas. Um worker inativo continua podendo se conectar, para entregar os
-- resultados que tiver pendentes.
module CadastroWorkers
  ( ComandoWorker (..)
  , executarComandoWorker
  , validarIdWorker
  , formatarListaWorkers
  ) where

import Data.Char (isControl, isSpace)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (TimeZone, defaultTimeLocale, formatTime, getCurrentTimeZone, utcToLocalTime)

import Database
  ( DBPool
  , WorkerCadastrado (..)
  , adicionarWorkerDB
  , definirAtivoWorkerDB
  , listarWorkersDB
  )
import Domain.Types (TipoWorker, WorkerId (..), codigoTipoWorker)

data ComandoWorker
  = Adicionar Text TipoWorker
  | Listar
  | Ativar Text
  | Desativar Text
  deriving (Show)

-- | Executa o comando e devolve o texto para o usuário (Left em caso de erro).
executarComandoWorker :: DBPool -> ComandoWorker -> IO (Either Text Text)
executarComandoWorker pool comando = case comando of
  Listar -> do
    fuso <- getCurrentTimeZone
    Right . formatarListaWorkers fuso <$> listarWorkersDB pool
  Adicionar texto tipo -> comId texto $ \wid -> do
    novo <- adicionarWorkerDB pool wid tipo
    pure $ if novo
      then Right $ "Worker " <> texto <> " (" <> codigoTipoWorker tipo <> ") cadastrado e ativo. Use o mesmo id \
                   \no campo \"workerId\" e o mesmo tipo no campo \"tipo\" do worker.json da máquina."
      else Left $ "Já existe um worker cadastrado com o id " <> texto <> "."
  Ativar texto -> comId texto $ \wid -> do
    existe <- definirAtivoWorkerDB pool wid True
    pure $ if existe
      then Right $ "Worker " <> texto <> " ativo: volta a receber demandas."
      else naoCadastrado texto
  Desativar texto -> comId texto $ \wid -> do
    existe <- definirAtivoWorkerDB pool wid False
    pure $ if existe
      then Right $ "Worker " <> texto <> " inativo: não recebe demandas novas. Uma demanda que ele \
                   \já esteja processando continua até o fim."
      else naoCadastrado texto
  where
    comId texto acao = either (pure . Left) acao (validarIdWorker texto)
    naoCadastrado texto = Left $
      "Não há worker cadastrado com o id " <> texto <> ". Use \"worker listar\" para ver os cadastrados."

-- | O id é comparado exatamente com o do worker.json; espaços e caracteres de
-- controle são recusados para evitar ids que parecem iguais e não são.
validarIdWorker :: Text -> Either Text WorkerId
validarIdWorker texto
  | T.null texto = Left "O id do worker não pode ser vazio."
  | T.any (\c -> isSpace c || isControl c) texto =
      Left $ "O id do worker não pode ter espaços nem caracteres de controle: \"" <> texto <> "\"."
  | otherwise = Right (WorkerId texto)

-- | Tabela com id, situação e último contato (no fuso informado).
formatarListaWorkers :: TimeZone -> [WorkerCadastrado] -> Text
formatarListaWorkers _ [] = "Nenhum worker cadastrado. Use \"worker adicionar ID\" para cadastrar."
formatarListaWorkers fuso workers = T.intercalate "\n" (map linha (cabecalho : map colunas workers))
  where
    cabecalho = ("ID", "TIPO", "SITUAÇÃO", "ÚLTIMO CONTATO")
    colunas w =
      ( unWorkerId (wcId w)
      , codigoTipoWorker (wcTipo w)
      , if wcAtivo w then "ativo" else "inativo"
      , maybe "nunca" (T.pack . formatTime defaultTimeLocale "%Y-%m-%d %H:%M:%S" . utcToLocalTime fuso)
          (wcUltimoContato w)
      )
    largura = maximum (map (\(i, _, _, _) -> T.length i) (cabecalho : map colunas workers))
    linha (i, t, s, u) = T.justifyLeft (largura + 2) ' ' i <> T.justifyLeft 6 ' ' t <> T.justifyLeft 10 ' ' s <> u
