{-# LANGUAGE OverloadedStrings #-}

-- | O que o worker precisa saber do script AutoHotkey do Physical Analyzer
-- (main.ahk): onde fica o config.ini dele e quais campos ele ajusta para cada
-- demanda.
module ScriptPA
  ( AjustesScript (..)
  , caminhoConfigIni
  , ajustarConfigIni
  , nomeDoArquivoUfdr
  , examinadorDoEmail
  , codigoSaidaProblemaAmbiente
  ) where

import Data.Char (isDigit)
import Data.Text (Text)
import qualified Data.Text as T
import System.FilePath (takeDirectory, (</>))

import ConfigIni
import Domain.Pastas (subpastaProcessadosPA)
import Domain.Types (Email (..))

-- | O script lê o config.ini da pasta em que está; o .bat que o executa fica
-- na mesma pasta.
caminhoConfigIni :: FilePath -> FilePath
caminhoConfigIni executavel = takeDirectory executavel </> "config.ini"

-- | Código de saída com que o script indica um problema da máquina, e não da
-- demanda (ex.: resolução de tela diferente da esperada, no ValidateScreen do
-- main.ahk). A demanda volta para a fila em vez de ir para ERRO. Precisa ser
-- igual ao ExitApp usado no script.
codigoSaidaProblemaAmbiente :: Int
codigoSaidaProblemaAmbiente = 2

-- | O que muda no config.ini de uma demanda para outra.
data AjustesScript = AjustesScript
  { ajPastaResultado :: FilePath
    -- ^ SaveTo: o relatório vai para @<pasta>\\2_Processados_Cellebrite@
  , ajExtracao       :: FilePath
    -- ^ File1 da seção Extractions: o EvidenceCollection.ufdx a processar
  , ajExaminador     :: Text
    -- ^ ExaminerName
  }

secaoRelatorio, secaoExtracoes :: Text
secaoRelatorio = "GenerateReport"
secaoExtracoes = "Extractions"

-- | Aplica os ajustes da demanda. A seção Extractions fica só com o File1: as
-- outras entradas (File2, File3...) são removidas, para que o Physical Analyzer
-- não processe extrações de outra demanda.
ajustarConfigIni :: AjustesScript -> ArquivoIni -> Either Text ArquivoIni
ajustarConfigIni ajustes ini =
  comValores secaoRelatorio
    [ ("SaveTo", T.pack (ajPastaResultado ajustes))
    , ("ReportSubDir", T.pack subpastaProcessadosPA)
    , ("ExaminerName", ajExaminador ajustes)
    ]
    (semChaves secaoExtracoes outraExtracao ini)
  >>= comValores secaoExtracoes [("File1", T.pack (ajExtracao ajustes))]
  where
    -- A chave chega normalizada (minúsculas)
    outraExtracao chave = case T.stripPrefix "file" chave of
      Just numero -> not (T.null numero) && T.all isDigit numero && numero /= "1"
      Nothing -> False

-- | Nome do relatório UFDR (campo FileName), se definido.
nomeDoArquivoUfdr :: ArquivoIni -> Maybe Text
nomeDoArquivoUfdr ini = case valorIni secaoRelatorio "FileName" ini of
  Just n | not (T.null n) -> Just n
  _ -> Nothing

-- | Nome do examinador a partir do e-mail do solicitante: a parte antes do
-- \@ (ex.: johnwick\@mpf.mp.br -> johnwick).
examinadorDoEmail :: Email -> Text
examinadorDoEmail (Email email) = T.strip (T.takeWhile (/= '@') email)
