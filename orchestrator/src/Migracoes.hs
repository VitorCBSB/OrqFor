{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

-- | Evolução da estrutura do banco: tabelas, colunas, índices e os dados que
-- precisem ser convertidos junto.
--
-- Cada migração é um arquivo em @sql/migracoes@ com apenas a mudança em relação
-- à anterior, embutido no executável na compilação. O banco guarda em
-- @PRAGMA user_version@ o número da última migração aplicada. Na inicialização,
-- as que faltam são aplicadas em ordem, cada uma em uma transação.
--
-- Para acrescentar uma migração, crie o arquivo com o próximo número e inclua-o
-- em 'migracoes'. Uma migração já aplicada em um banco cujos dados importam não
-- deve mais ser editada: esse banco não a executaria de novo. Correções viram
-- uma migração nova.
--
-- Mudanças que o @ALTER TABLE@ do SQLite não faz (trocar tipo ou restrição de
-- coluna) exigem recriar a tabela. Se a tabela for referenciada por chave
-- estrangeira, isso pede @PRAGMA foreign_keys = OFF@, que não tem efeito dentro
-- de transação; ver "Making Other Kinds Of Table Schema Changes" na documentação
-- do SQLite antes de escrever uma migração assim.
module Migracoes
  ( Migracao (..)
  , migracoes
  , versaoAtual
  , PlanoMigracao (..)
  , planejarMigracao
  , comandosSQL
  , aplicarMigracoes
  ) where

import Control.Monad (when)
import Data.FileEmbed (embedFile, makeRelativeToProject)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8)
import Data.Time (defaultTimeLocale, formatTime, getZonedTime)
import Database.SQLite.Simple (Connection, Only (..), Query (..), execute, execute_, query_, withTransaction)
import System.Directory (doesFileExist)

import Log (registrar)
import Util (tentar)

data Migracao = Migracao
  { migNumero :: Int
  , migNome   :: Text
  , migSQL    :: Text
  }

-- | Todas as migrações, em ordem, numeradas de 1 em diante sem lacunas.
migracoes :: [Migracao]
migracoes =
  [ Migracao 1 "001_inicial"
      (decodeUtf8 $(makeRelativeToProject "sql/migracoes/001_inicial.sql" >>= embedFile))
  ]

-- | Versão da estrutura que este executável conhece.
versaoAtual :: Int
versaoAtual = length migracoes

data PlanoMigracao
  = EstruturaAtualizada
  | BancoMaisNovo
    -- ^ O banco foi migrado por um executável mais novo que este
  | Migrar [Migracao]

-- | O que fazer com um banco cuja @user_version@ é a informada.
planejarMigracao :: Int -> PlanoMigracao
planejarMigracao versaoBanco
  | versaoBanco > versaoAtual = BancoMaisNovo
  | null pendentes = EstruturaAtualizada
  | otherwise = Migrar pendentes
  where
    pendentes = filter ((> versaoBanco) . migNumero) migracoes

-- | Instruções de um arquivo .sql. Linhas que começam com @--@ são comentários.
-- A separação é feita por @;@, então nenhuma instrução pode ter @;@ dentro de um
-- texto (nem gatilhos com vários comandos).
comandosSQL :: Text -> [Text]
comandosSQL conteudo =
  filter (not . T.null) $ map T.strip $ T.splitOn ";" $ T.unlines
    [ linha | linha <- T.lines conteudo, not ("--" `T.isPrefixOf` T.stripStart linha) ]

-- | Leva o banco à 'versaoAtual'. Antes de migrar um banco que já tinha
-- estrutura (versão maior que 0), grava uma cópia dele ao lado, para que os
-- dados possam ser recuperados se uma migração der errado. As cópias não são
-- apagadas pelo orquestrador.
aplicarMigracoes :: FilePath -> Connection -> IO ()
aplicarMigracoes caminhoBanco conn = do
  when (map migNumero migracoes /= [1 .. length migracoes]) $
    ioError $ userError "A lista 'migracoes' precisa estar numerada de 1 em diante, sem lacunas."
  [Only versaoBanco] <- query_ conn "PRAGMA user_version;"
  case planejarMigracao versaoBanco of
    EstruturaAtualizada ->
      registrar "Banco" $ "Estrutura na versão " <> T.pack (show versaoBanco) <> "."
    BancoMaisNovo ->
      ioError $ userError $ "O banco " <> caminhoBanco <> " está na versão " <> show versaoBanco
        <> ", mas este executável só conhece até a versão " <> show versaoAtual
        <> ". Use um executável do orquestrador mais novo."
    Migrar pendentes -> do
      when (versaoBanco > 0) $ do
        copia <- gravarCopia
        registrar "Banco" $ "Cópia do banco antes da migração: " <> T.pack copia
      mapM_ (aplicar versaoBanco) pendentes
      registrar "Banco" $ "Estrutura atualizada da versão " <> T.pack (show versaoBanco)
        <> " para a " <> T.pack (show versaoAtual) <> "."
  where
    aplicar versaoBanco m = do
      registrar "Banco" $ "Aplicando a migração " <> migNome m <> "..."
      r <- tentar $ withTransaction conn $ do
        mapM_ (execute_ conn . Query) (comandosSQL (migSQL m))
        execute_ conn (Query ("PRAGMA user_version = " <> T.pack (show (migNumero m)) <> ";"))
      case r of
        Right () -> pure ()
        -- A transação foi desfeita; as migrações anteriores desta inicialização, não
        Left e -> do
          [Only versao] <- query_ conn "PRAGMA user_version;"
          ioError $ userError $ "A migração " <> T.unpack (migNome m) <> " falhou e foi desfeita; o banco está na versão "
            <> show (versao :: Int) <> " (era " <> show versaoBanco <> " ao iniciar). Erro: " <> show e

    -- orquestrador.db.antes-v2; se já existir (migração anterior que falhou),
    -- acrescenta data e hora em vez de sobrescrever.
    gravarCopia = do
      let nome = caminhoBanco <> ".antes-v" <> show versaoAtual
      existe <- doesFileExist nome
      destino <- if not existe then pure nome else do
        agora <- getZonedTime
        pure (nome <> "-" <> formatTime defaultTimeLocale "%Y%m%d-%H%M%S" agora)
      -- VACUUM INTO grava uma cópia consistente, mesmo com o banco em modo WAL
      execute conn "VACUUM INTO ?" (Only destino)
      pure destino
