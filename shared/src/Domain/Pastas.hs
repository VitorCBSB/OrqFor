{-# LANGUAGE OverloadedStrings #-}

-- | Estrutura da pasta compartilhada, comum ao orquestrador e aos workers.
--
-- Cada lado conhece a raiz da pasta compartilhada pelo próprio caminho (campo
-- "pastaCompartilhada" do worker.json e do orquestrador.json, ex.:
-- @C:\\Compartilhado@ num worker e @/mnt/shared@ no orquestrador); entre eles
-- trafegam apenas caminhos relativos a essa raiz ('Domain.Types.CaminhoCompartilhado').
--
-- > <raiz>\
-- >     Demandas\<caminho informado pelo perito>\
-- >         EvidenceCollection.ufdx      a extração a processar
-- >     Processados\SP_<ano>_<número>\
-- >         2_Processados_Cellebrite\    saída do Physical Analyzer, com o .ufdr
-- >         3_Processados_IPED\          saída do IPED
-- >         Dados_Processados.7z         as duas pastas acima, compactadas com senha
-- >         Dados_Processados.7z.sha256  o hash SHA-256 do .7z
-- >         Dados_Processados_senha.txt  a senha do .7z
module Domain.Pastas
  ( pastaEntradas
  , pastaResultados
  , arquivoEvidencia
  , subpastaProcessadosPA
  , subpastaProcessadosIPED
  , arquivoCompactado
  , arquivoSenhaCompactado
  , caminhoDaEntrada
  , caminhoDoResultado
  , caminhoLocal
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import System.FilePath (joinPath, (</>))

import Domain.Types (CaminhoCompartilhado (..), SolicitacaoPericial (..))

-- | Onde os peritos colocam as extrações a processar.
pastaEntradas :: Text
pastaEntradas = "Demandas"

-- | Onde ficam os resultados, uma pasta por SP.
pastaResultados :: Text
pastaResultados = "Processados"

-- | Arquivo da extração que o Physical Analyzer abre (File1 do config.ini do
-- script). Precisa estar diretamente na pasta informada pelo perito.
arquivoEvidencia :: FilePath
arquivoEvidencia = "EvidenceCollection.ufdx"

-- | Saída do Physical Analyzer (campo ReportSubDir do config.ini do script).
subpastaProcessadosPA :: FilePath
subpastaProcessadosPA = "2_Processados_Cellebrite"

-- | Saída do IPED.
subpastaProcessadosIPED :: FilePath
subpastaProcessadosIPED = "3_Processados_IPED"

-- | As saídas do Physical Analyzer e do IPED, compactadas pelo 7-Zip com senha.
arquivoCompactado :: FilePath
arquivoCompactado = "Dados_Processados.7z"

-- | Texto puro com a senha de 'arquivoCompactado', na mesma pasta. Deve ser
-- apagado depois que a senha constar do laudo.
arquivoSenhaCompactado :: FilePath
arquivoSenhaCompactado = "Dados_Processados_senha.txt"

-- | Caminho da extração a partir do que o perito digitou no formulário, que é
-- relativo à pasta 'pastaEntradas'. Aceita "\\" ou "/" como separador; recusa
-- caminhos vazios, absolutos ou que saiam da pasta (com "..").
caminhoDaEntrada :: Text -> Either Text CaminhoCompartilhado
caminhoDaEntrada digitado
  | null componentes = Left "Informe a pasta a processar."
  | absoluto = Left ("Informe o caminho a partir da pasta " <> pastaEntradas <> ", sem a unidade ou o servidor (ex.: SP_2026_3194\\Celular_01).")
  | ".." `elem` componentes = Left "O caminho não pode conter \"..\"."
  | otherwise = Right (CaminhoCompartilhado (T.intercalate "/" (pastaEntradas : componentes)))
  where
    texto = T.replace "\\" "/" (T.strip digitado)
    absoluto = "/" `T.isPrefixOf` texto || ":" `T.isInfixOf` T.takeWhile (/= '/') texto
    componentes = filter (\c -> not (T.null c) && c /= ".") (map T.strip (T.splitOn "/" texto))

-- | Pasta dos resultados da SP: Processados/SP_<ano>_<número>.
caminhoDoResultado :: SolicitacaoPericial -> CaminhoCompartilhado
caminhoDoResultado sp = CaminhoCompartilhado
  (pastaResultados <> "/SP_" <> T.pack (show (ano sp)) <> "_" <> T.pack (show (numero sp)))

-- | Caminho no sistema de quem lê, a partir da raiz que ele conhece.
caminhoLocal :: FilePath -> CaminhoCompartilhado -> FilePath
caminhoLocal raiz (CaminhoCompartilhado relativo) =
  raiz </> joinPath (map T.unpack (T.splitOn "/" relativo))
