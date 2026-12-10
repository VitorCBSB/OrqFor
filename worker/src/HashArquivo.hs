{-# LANGUAGE OverloadedStrings #-}

-- | Arquivos de verificação de integridade no formato do sha256sum (GNU
-- coreutils), que o OpenHashTab (opção "Hashes" do menu de contexto) e o
-- "sha256sum -c" sabem conferir.
module HashArquivo
  ( gravarArquivoSha256
  , gravarHashRegistrado
  , linhaSha256
  ) where

import Crypto.Hash (Digest, SHA256, hashlazy)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.FilePath (takeFileName)

import Util (tentar)

-- | Linha do arquivo .sha256: o hash em hexadecimal minúsculo, dois espaços e o
-- nome do arquivo, sem caminho (o .sha256 fica na mesma pasta), terminando em
-- LF. O segundo espaço indica leitura em modo texto ("*" seria modo binário);
-- para SHA-256 o resultado é o mesmo.
linhaSha256 :: Text -> FilePath -> Text
linhaSha256 hash nome = hash <> "  " <> T.pack nome <> "\n"

-- | 'gravarArquivoSha256' com o hash registrado pela função de log informada e
-- as falhas devolvidas como mensagem.
gravarHashRegistrado :: (Text -> IO ()) -> FilePath -> IO (Either Text ())
gravarHashRegistrado anotar arquivo = do
  r <- tentar (gravarArquivoSha256 arquivo)
  case r of
    Left e -> pure (Left ("Não foi possível gravar o hash de " <> T.pack arquivo <> ": " <> T.pack (show e)))
    Right hash -> do
      anotar ("SHA-256 de " <> T.pack arquivo <> ": " <> hash <> " (gravado em "
              <> T.pack (takeFileName arquivo) <> ".sha256)")
      pure (Right ())

-- | Calcula o SHA-256 do arquivo e grava @<arquivo>.sha256@ ao lado dele.
-- Devolve o hash. O arquivo é lido em partes, sem carregá-lo inteiro na memória.
gravarArquivoSha256 :: FilePath -> IO Text
gravarArquivoSha256 arquivo = do
  conteudo <- BL.readFile arquivo
  let hash = T.pack (show (hashlazy conteudo :: Digest SHA256))
  BS.writeFile (arquivo <> ".sha256") (TE.encodeUtf8 (linhaSha256 hash (takeFileName arquivo)))
  pure hash
