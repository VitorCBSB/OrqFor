{-# LANGUAGE OverloadedStrings #-}

-- | Leitura e alteração pontual de arquivos .ini, preservando o resto do arquivo:
-- comentários, ordem das linhas, quebras de linha e codificação.
--
-- A codificação importa porque o AutoHotkey lê o .ini pela API do Windows
-- (GetPrivateProfileString), que entende UTF-16 LE (com BOM) ou ANSI, mas não
-- UTF-8: um arquivo em UTF-8 é lido como ANSI, e os acentos chegam trocados ao
-- script. Arquivos sem BOM são tratados byte a byte: as linhas não alteradas são
-- gravadas exatamente como estavam.
module ConfigIni
  ( ArquivoIni
  , lerIni
  , gravarIni
  , valorIni
  , comValores
  , semChaves
  ) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Char (isAscii)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import System.Directory (renameFile)

data Codificacao
  = Utf16LE      -- ^ com BOM; é o que o Bloco de Notas chama de "Unicode"
  | Utf8ComBom
  | Bytes        -- ^ sem BOM (ANSI ou ASCII): preservado byte a byte
  deriving (Show, Eq)

data ArquivoIni = ArquivoIni
  { iniCodificacao :: Codificacao
  , iniTexto :: Text
  }

lerIni :: FilePath -> IO ArquivoIni
lerIni caminho = decodificar <$> BS.readFile caminho

-- | Grava num arquivo temporário e o renomeia, para que um .ini pela metade
-- nunca seja lido pelo script.
gravarIni :: FilePath -> ArquivoIni -> IO ()
gravarIni caminho ini = do
  let temporario = caminho <> ".tmp"
  BS.writeFile temporario (codificar ini)
  renameFile temporario caminho

decodificar :: BS.ByteString -> ArquivoIni
decodificar bytes
  | BS.take 2 bytes == BS.pack [0xFF, 0xFE] =
      ArquivoIni Utf16LE (TE.decodeUtf16LEWith lenientDecode (BS.drop 2 bytes))
  | BS.take 3 bytes == BS.pack [0xEF, 0xBB, 0xBF] =
      ArquivoIni Utf8ComBom (TE.decodeUtf8With lenientDecode (BS.drop 3 bytes))
  | otherwise =
      -- Latin-1 mapeia cada byte num caractere, então a volta é exata
      ArquivoIni Bytes (TE.decodeLatin1 bytes)

codificar :: ArquivoIni -> BS.ByteString
codificar (ArquivoIni Utf16LE t) = BS.pack [0xFF, 0xFE] <> TE.encodeUtf16LE t
codificar (ArquivoIni Utf8ComBom t) = BS.pack [0xEF, 0xBB, 0xBF] <> TE.encodeUtf8 t
-- Todos os caracteres vieram do Latin-1 ou são ASCII (garantido por 'comValores')
codificar (ArquivoIni Bytes t) = BS8.pack (T.unpack t)

-- | Valor de uma chave numa seção (nomes sem distinção de maiúsculas, como na
-- API do Windows). Espaços nas pontas e aspas em volta são removidos.
valorIni :: Text -> Text -> ArquivoIni -> Maybe Text
valorIni secao chave ini =
  case [ valorDaLinha l | (s, l) <- linhasComSecao ini
                        , s == Just (dobrar secao)
                        , chaveDaLinha l == Just (dobrar chave) ] of
    (v : _) -> Just v
    [] -> Nothing
  where
    valorDaLinha l = semAspas (T.strip (T.drop 1 (T.dropWhile (/= '=') l)))
    semAspas v
      | T.length v >= 2, "\"" `T.isPrefixOf` v, "\"" `T.isSuffixOf` v = T.drop 1 (T.dropEnd 1 v)
      | otherwise = v

-- | Define valores numa seção. Chaves existentes têm só o valor trocado; chaves
-- ausentes são inseridas logo depois do cabeçalho da seção; uma seção ausente
-- é acrescentada ao fim. O resto do arquivo não muda.
--
-- Fora do UTF-16, os valores precisam ser ASCII: o AutoHotkey leria os acentos
-- trocados (ver o início do módulo).
comValores :: Text -> [(Text, Text)] -> ArquivoIni -> Either Text ArquivoIni
comValores secao pares ini
  | iniCodificacao ini /= Utf16LE, not (all (T.all isAscii . snd) pares) = Left
      "o arquivo não está em UTF-16 e o valor a gravar tem caracteres fora do ASCII (ex.: acentos), \
      \que o AutoHotkey leria trocados; use um caminho sem acentos ou salve o arquivo como \
      \UTF-16 LE (\"Unicode\" no Bloco de Notas)"
  | otherwise = Right ini { iniTexto = T.intercalate "\n" novasLinhas }
  where
    alvo = Just (dobrar secao)
    anotadas = linhasComSecao ini
    segmentos = T.splitOn "\n" (iniTexto ini)
    paresDobrados = [ (dobrar k, v) | (k, v) <- pares ]
    existentes = [ k | (s, l) <- anotadas, s == alvo, Just k <- [chaveDaLinha l] ]
    faltando = [ (k, v) | (k, v) <- pares, dobrar k `notElem` existentes ]
    -- "\r" ao fim das linhas novas se o arquivo usa CRLF
    fim = if "\r\n" `T.isInfixOf` iniTexto ini then "\r" else ""
    temSecao = or [ s == alvo && isJust (secaoDaLinha l) | (s, l) <- anotadas ]

    novasLinhas
      | temSecao = concat (zipWith transformar anotadas segmentos)
      | otherwise = case reverse segmentos of
          ("" : resto) -> reverse resto <> novaSecao <> [""]
          (ultima : resto) -> reverse resto <> [ultima <> fim] <> novaSecao <> [""]
          [] -> novaSecao <> [""]

    novaSecao = ("[" <> secao <> "]" <> fim) : [ k <> "=" <> v <> fim | (k, v) <- pares ]

    transformar (s, l) segmento
      | s == alvo, isJust (secaoDaLinha l) =
          segmento : [ k <> "=" <> v <> fim | (k, v) <- faltando ]
      | s == alvo, Just k <- chaveDaLinha l, Just v <- lookup k paresDobrados =
          [T.takeWhile (/= '=') l <> "=" <> v <> snd (separarCR segmento)]
      | otherwise = [segmento]

-- | Remove as linhas da seção cujas chaves satisfazem o critério. O critério
-- recebe a chave normalizada (sem distinção de maiúsculas, ver 'dobrar'). O
-- resto do arquivo não muda.
semChaves :: Text -> (Text -> Bool) -> ArquivoIni -> ArquivoIni
semChaves secao remover ini = ini { iniTexto = T.intercalate "\n" mantidas }
  where
    alvo = Just (dobrar secao)
    mantidas =
      [ segmento
      | ((s, l), segmento) <- zip (linhasComSecao ini) (T.splitOn "\n" (iniTexto ini))
      , not (s == alvo && maybe False remover (chaveDaLinha l))
      ]

-- | Cada linha (sem o "\r" final) com a seção em que está, já normalizada.
-- A linha de cabeçalho é anotada com a própria seção.
linhasComSecao :: ArquivoIni -> [(Maybe Text, Text)]
linhasComSecao ini = anotar Nothing (map (fst . separarCR) (T.splitOn "\n" (iniTexto ini)))
  where
    anotar _ [] = []
    anotar atual (l : ls) = case secaoDaLinha l of
      Just s -> (Just s, l) : anotar (Just s) ls
      Nothing -> (atual, l) : anotar atual ls

separarCR :: Text -> (Text, Text)
separarCR l = case T.unsnoc l of
  Just (resto, '\r') -> (resto, "\r")
  _ -> (l, "")

secaoDaLinha :: Text -> Maybe Text
secaoDaLinha l
  | "[" `T.isPrefixOf` s, "]" `T.isSuffixOf` s = Just (dobrar (T.strip (T.drop 1 (T.dropEnd 1 s))))
  | otherwise = Nothing
  where
    s = T.strip l

chaveDaLinha :: Text -> Maybe Text
chaveDaLinha l
  | isJust (secaoDaLinha l) = Nothing
  | T.take 1 s `elem` [";", "#"] = Nothing
  | T.any (== '=') s = Just (dobrar (T.strip (T.takeWhile (/= '=') s)))
  | otherwise = Nothing
  where
    s = T.stripStart l

dobrar :: Text -> Text
dobrar = T.toCaseFold
