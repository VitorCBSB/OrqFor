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
-- >     Processados\SP_<ano>_<número>\<o mesmo caminho informado>\
-- >         2_Processados_Cellebrite\    saída do Physical Analyzer, com o .ufdr
-- >         3_Processados_IPED\          saída do IPED
-- >         Dados_Processados.7z         as duas pastas acima, compactadas com senha
-- >         Dados_Processados.7z.sha256  o hash SHA-256 do .7z
-- >         Dados_Processados_senha.txt  a senha do .7z
--
-- Ex.: na SP 123/2026, Demandas\Foo\Celular_01 tem os resultados em
-- Processados\SP_2026_123\Foo\Celular_01. Como o caminho inteiro é
-- reproduzido, duas entradas diferentes nunca têm a mesma pasta de resultados.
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
  , caminhoCompartilhadoDe
  , componentesCaminho
  , juntarComponentes
  , relativoAEntradas
  , contidoEm
  , sobrepostos
  ) where

import Data.List (isPrefixOf)
import Data.Text (Text)
import qualified Data.Text as T
import System.FilePath (isRelative, joinPath, makeRelative, splitDirectories, (</>))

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
  | otherwise = Right (juntarComponentes (pastaEntradas : componentes))
  where
    -- O texto digitado é lido aceitando os dois separadores
    texto = T.replace "\\" "/" (T.strip digitado)
    absoluto = "/" `T.isPrefixOf` texto || ":" `T.isInfixOf` T.takeWhile (/= '/') texto
    componentes = filter (\c -> not (T.null c) && c /= ".") (map T.strip (T.splitOn "/" texto))

-- | Pasta dos resultados de uma entrada: Processados/SP_<ano>_<número>/ seguido
-- do caminho da entrada a partir de Demandas.
caminhoDoResultado :: SolicitacaoPericial -> CaminhoCompartilhado -> CaminhoCompartilhado
caminhoDoResultado sp entrada =
  juntarComponentes (pastaResultados : pastaDaSP : componentesCaminho (relativoAEntradas entrada))
  where
    pastaDaSP = "SP_" <> T.pack (show (ano sp)) <> "_" <> T.pack (show (numero sp))

-- | O caminho sem o "Demandas" inicial (ex.: Demandas/Foo/Celular_01 ->
-- Foo/Celular_01), como o perito o digitou.
relativoAEntradas :: CaminhoCompartilhado -> CaminhoCompartilhado
relativoAEntradas entrada = case componentesCaminho entrada of
  primeiro : resto | primeiro == pastaEntradas -> juntarComponentes resto
  _ -> entrada

-- | Os nomes que formam o caminho. Com 'juntarComponentes', é o único lugar que
-- conhece o separador de 'CaminhoCompartilhado', que é sempre "/", qualquer que
-- seja o sistema de quem o lê: a conversão para o sistema local fica com
-- 'caminhoLocal'.
componentesCaminho :: CaminhoCompartilhado -> [Text]
componentesCaminho = T.splitOn separador . unCaminho

juntarComponentes :: [Text] -> CaminhoCompartilhado
juntarComponentes = CaminhoCompartilhado . T.intercalate separador

separador :: Text
separador = "/"

-- | Se o primeiro caminho é o segundo ou fica dentro dele. Maiúsculas e
-- minúsculas não são diferenciadas, como no sistema de arquivos do Windows.
contidoEm :: CaminhoCompartilhado -> CaminhoCompartilhado -> Bool
contidoEm a b = normalizados b `isPrefixOf` normalizados a
  where
    normalizados = map T.toCaseFold . componentesCaminho

-- | Se um dos caminhos é o outro ou fica dentro dele.
sobrepostos :: CaminhoCompartilhado -> CaminhoCompartilhado -> Bool
sobrepostos a b = contidoEm a b || contidoEm b a

-- | Caminho no sistema de quem lê, a partir da raiz que ele conhece.
caminhoLocal :: FilePath -> CaminhoCompartilhado -> FilePath
caminhoLocal raiz caminho = raiz </> joinPath (map T.unpack (componentesCaminho caminho))

-- | O inverso de 'caminhoLocal': o caminho compartilhado de um arquivo local que
-- fica dentro da raiz. Nothing se ele está fora dela.
caminhoCompartilhadoDe :: FilePath -> FilePath -> Maybe CaminhoCompartilhado
caminhoCompartilhadoDe raiz local
  | isRelative relativo = Just (juntarComponentes (map T.pack (splitDirectories relativo)))
  | otherwise = Nothing
  where
    relativo = makeRelative raiz local
