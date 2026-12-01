{-# LANGUAGE OverloadedStrings #-}

-- | O que o worker precisa saber do script AutoHotkey do Physical Analyzer
-- (main.ahk): onde fica o config.ini dele e quais campos definem a saída.
module ScriptPA
  ( caminhoConfigIni
  , ajustarConfigIni
  , nomeDoArquivoUfdr
  , codigoSaidaProblemaAmbiente
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import System.FilePath (takeDirectory, (</>))

import ConfigIni
import Domain.Pastas (subpastaProcessadosPA)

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

secaoRelatorio :: Text
secaoRelatorio = "GenerateReport"

-- | Faz o relatório do Physical Analyzer ser gravado em
-- @<pastaDaDemanda>\\2_Processados_Cellebrite@.
ajustarConfigIni :: FilePath -> ArquivoIni -> Either Text ArquivoIni
ajustarConfigIni pastaDaDemanda =
  comValores secaoRelatorio
    [ ("SaveTo", T.pack pastaDaDemanda)
    , ("ReportSubDir", T.pack subpastaProcessadosPA)
    ]

-- | Nome do relatório UFDR (campo FileName), se definido.
nomeDoArquivoUfdr :: ArquivoIni -> Maybe Text
nomeDoArquivoUfdr ini = case valorIni secaoRelatorio "FileName" ini of
  Just n | not (T.null n) -> Just n
  _ -> Nothing
