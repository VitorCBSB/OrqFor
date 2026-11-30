{-# LANGUAGE OverloadedStrings #-}

-- | O que o worker precisa saber do script AutoHotkey do Physical Analyzer
-- (main.ahk): onde fica o config.ini dele e quais campos definem a saída.
module ScriptPA
  ( subdirPA
  , subdirIPED
  , caminhoConfigIni
  , ajustarConfigIni
  , nomeDoArquivoUfdr
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import System.FilePath (takeDirectory, (</>))

import ConfigIni

-- | Subpasta da pasta da demanda com a saída do Physical Analyzer (campo
-- ReportSubDir do config.ini).
subdirPA :: FilePath
subdirPA = "2_Processados_Cellebrite"

-- | Subpasta da pasta da demanda com a saída do IPED.
subdirIPED :: FilePath
subdirIPED = "3_Processados_IPED"

-- | O script lê o config.ini da pasta em que está; o .bat que o executa fica
-- na mesma pasta.
caminhoConfigIni :: FilePath -> FilePath
caminhoConfigIni executavel = takeDirectory executavel </> "config.ini"

secaoRelatorio :: Text
secaoRelatorio = "GenerateReport"

-- | Faz o relatório do Physical Analyzer ser gravado em
-- @<pastaDaDemanda>\\2_Processados_Cellebrite@.
ajustarConfigIni :: FilePath -> ArquivoIni -> Either Text ArquivoIni
ajustarConfigIni pastaDaDemanda =
  comValores secaoRelatorio
    [ ("SaveTo", T.pack pastaDaDemanda)
    , ("ReportSubDir", T.pack subdirPA)
    ]

-- | Nome do relatório UFDR (campo FileName), se definido.
nomeDoArquivoUfdr :: ArquivoIni -> Maybe Text
nomeDoArquivoUfdr ini = case valorIni secaoRelatorio "FileName" ini of
  Just n | not (T.null n) -> Just n
  _ -> Nothing
