{-# LANGUAGE OverloadedStrings #-}

-- | Senhas aleatórias para os arquivos compactados.
--
-- Os caracteres vêm de uma fonte criptográfica de aleatoriedade do sistema
-- (biblioteca crypton). Ficam de fora os caracteres fáceis de confundir ao ler
-- ou digitar (I, O, l, o, 0, 1) e os que costumam dar problema em linha de
-- comando (aspas, espaço, \, ^, %, &, |, <, >).
module Senha
  ( gerarSenha
  , senhaValida
  , comprimentoSenha
  ) where

import Control.Monad (replicateM)
import Crypto.Random (getRandomBytes)
import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text as T

comprimentoSenha :: Int
comprimentoSenha = 22

maiusculas, minusculas, digitos, especiais :: String
maiusculas = "ABCDEFGHJKLMNPQRSTUVWXYZ"
minusculas = "abcdefghijkmnpqrstuvwxyz"
digitos = "23456789"
especiais = "!#$*+-.:=?@_~"

alfabeto :: String
alfabeto = maiusculas <> minusculas <> digitos <> especiais

-- | Tem o comprimento certo e ao menos um caractere de cada grupo.
senhaValida :: Text -> Bool
senhaValida senha =
  T.length senha == comprimentoSenha
    && all (\grupo -> T.any (`elem` grupo) senha) [maiusculas, minusculas, digitos, especiais]

-- | Sorteia cada caractere do alfabeto inteiro e repete o sorteio enquanto
-- faltar algum grupo. Isso mantém todas as senhas válidas igualmente
-- prováveis; a repetição é rara.
gerarSenha :: IO Text
gerarSenha = do
  senha <- T.pack <$> replicateM comprimentoSenha caractereAleatorio
  if senhaValida senha then pure senha else gerarSenha

-- | Caractere uniforme do alfabeto. Bytes acima do maior múltiplo do tamanho
-- do alfabeto são descartados, para que nenhum caractere saia mais que outro.
caractereAleatorio :: IO Char
caractereAleatorio = do
  bytes <- getRandomBytes 1 :: IO BS.ByteString
  let tamanho = length alfabeto
      byte = fromIntegral (BS.head bytes) :: Int
  if byte < 256 - 256 `mod` tamanho
    then pure (alfabeto !! (byte `mod` tamanho))
    else caractereAleatorio
