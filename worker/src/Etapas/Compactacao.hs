{-# LANGUAGE OverloadedStrings #-}

-- | Etapas finais: compactação dos resultados num .7z com senha e cálculo do
-- hash do .7z.
module Etapas.Compactacao
  ( compactarResultados
  ) where

import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory (doesFileExist)
import System.FilePath ((</>))

import Ambiente (Ambiente (..))
import ConfigWorker (ConfigWorker (..))
import Domain.Pastas (arquivoCompactado, arquivoSenhaCompactado, subpastaProcessadosIPED, subpastaProcessadosPA)
import Domain.Types (EtapaProcessamento (CalculandoHash, Compactando))
import Etapas.Contexto
import Etapas.Programa
import HashArquivo (gravarHashRegistrado)
import Senha (gerarSenha)
import Util (tentar)

-- | Compacta as saídas do PA e do IPED num único .7z com senha e grava o hash
-- dele. O -mhe=on criptografa também os nomes dos arquivos. A senha é gravada
-- antes da compactação, para que nunca exista um .7z sem a senha dele.
compactarResultados :: Contexto -> Passo ()
compactarResultados ctx = do
  etapa ctx Compactando
  senha <- gerarSenha
  let segredo = T.unpack senha
      opcoes = opcoesPadrao { opSegredos = [segredo] }
  jaExiste <- doesFileExist caminhoCompactado
  if jaExiste
    then pure (Left (Falha ("O arquivo " <> T.pack caminhoCompactado <> " já existe e não é sobrescrito.")))
    else
      comoFalha (gravarSenha caminhoSenha senha) >>? \() ->
      rodar ctx "7-Zip" compactador pasta
        ["a", "-t7z", "-mx=5", "-mhe=on", "-p" <> segredo, "--", arquivoCompactado, subpastaProcessadosPA, subpastaProcessadosIPED]
        opcoes >>? \() ->
      rodar ctx "7-Zip (teste do arquivo)" compactador pasta ["t", "-p" <> segredo, "--", arquivoCompactado] opcoes >>? \() -> do
        anotar ctx ("resultados compactados em " <> T.pack caminhoCompactado <> "; senha em " <> T.pack caminhoSenha)
        -- Etapa própria: para um .7z grande, o cálculo leva minutos
        etapa ctx CalculandoHash
        comoFalha (gravarHashRegistrado (anotar ctx) caminhoCompactado)
  where
    compactador = cfgCompactador (ambConfig (ctxAmbiente ctx))
    pasta = ctxPasta ctx
    caminhoCompactado = pasta </> arquivoCompactado
    caminhoSenha = pasta </> arquivoSenhaCompactado

-- | Grava a senha sozinha no arquivo, sem quebra de linha, para que ela possa
-- ser copiada inteira sem levar caracteres a mais.
gravarSenha :: FilePath -> Text -> IO (Either Text ())
gravarSenha arquivo senha = do
  r <- tentar (BS.writeFile arquivo (TE.encodeUtf8 senha))
  pure $ case r of
    Left e -> Left ("Não foi possível gravar a senha em " <> T.pack arquivo <> ": " <> T.pack (show e))
    Right () -> Right ()
