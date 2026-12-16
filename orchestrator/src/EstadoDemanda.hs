{-# LANGUAGE OverloadedStrings #-}

-- | Estados de uma demanda como gravados no banco (tabela @estados_processamento@).
--
-- Este é o único lugar do código Haskell que conhece os ids numéricos dos
-- estados. Eles precisam coincidir com os inseridos em @sql/migracoes@; a
-- correspondência é verificada na inicialização do banco ('verificarEstados'
-- em "Database").
module EstadoDemanda
  ( EstadoDemanda (..)
  , idEstado
  , codigoEstado
  , estadoDaEtapa
  , estadosEmExecucao
  , estadosNaoConcluidos
  , filaDoTipo
  ) where

import Data.Text (Text)
import Database.SQLite.Simple.ToField (ToField (..))

import Domain.Types (EtapaProcessamento (..), TipoWorker (..))

data EstadoDemanda
  = EstadoNaFilaPA
  | EstadoNaFilaIPED
  | EstadoInicializando
  | EstadoExecutandoPA
  | EstadoExecutandoIPED
  | EstadoCompactando
  | EstadoCalculandoHash
  | EstadoEnviando
  | EstadoFinalizado
  | EstadoErro
  | EstadoCancelado
  deriving (Show, Eq, Enum, Bounded)

-- | Id na tabela @estados_processamento@.
idEstado :: EstadoDemanda -> Int
idEstado EstadoNaFilaIPED = 10
idEstado EstadoNaFilaPA         = 1
idEstado EstadoInicializando  = 2
idEstado EstadoExecutandoPA   = 3
idEstado EstadoExecutandoIPED = 4
idEstado EstadoFinalizado     = 5
idEstado EstadoErro           = 6
idEstado EstadoCancelado      = 7
idEstado EstadoCompactando    = 8
idEstado EstadoCalculandoHash = 9
idEstado EstadoEnviando       = 11

-- | Coluna @codigo@ da tabela @estados_processamento@.
codigoEstado :: EstadoDemanda -> Text
codigoEstado EstadoNaFilaPA       = "NA_FILA_PA"
codigoEstado EstadoNaFilaIPED     = "NA_FILA_IPED"
codigoEstado EstadoInicializando  = "INICIALIZANDO"
codigoEstado EstadoExecutandoPA   = "EXECUTANDO_PA"
codigoEstado EstadoExecutandoIPED = "EXECUTANDO_IPED"
codigoEstado EstadoFinalizado     = "FINALIZADO"
codigoEstado EstadoErro           = "ERRO"
codigoEstado EstadoCancelado      = "CANCELADO"
codigoEstado EstadoCompactando    = "COMPACTANDO"
codigoEstado EstadoCalculandoHash = "CALCULANDO_HASH"
codigoEstado EstadoEnviando       = "ENVIANDO_RESULTADOS"

-- | Gravado no banco como o id numérico.
instance ToField EstadoDemanda where
  toField = toField . idEstado

-- | Estado correspondente a uma etapa reportada pelo worker.
estadoDaEtapa :: EtapaProcessamento -> EstadoDemanda
estadoDaEtapa Inicializando  = EstadoInicializando
estadoDaEtapa ExecutandoPA   = EstadoExecutandoPA
estadoDaEtapa ExecutandoIPED = EstadoExecutandoIPED
estadoDaEtapa Compactando    = EstadoCompactando
estadoDaEtapa CalculandoHash = EstadoCalculandoHash
estadoDaEtapa EnviandoResultados = EstadoEnviando

-- | Demanda atribuída a um worker e ainda não finalizada. É o que a
-- reconciliação considera "em andamento" ao procurar demandas órfãs.
estadosEmExecucao :: [EstadoDemanda]
estadosEmExecucao = [EstadoInicializando, EstadoExecutandoPA, EstadoExecutandoIPED, EstadoCompactando
                    , EstadoCalculandoHash, EstadoEnviando]

-- | Demanda que ainda não terminou: na fila ou em execução. É o que o filtro
-- "Em andamento" da interface Web exibe.
estadosNaoConcluidos :: [EstadoDemanda]
estadosNaoConcluidos = EstadoNaFilaPA : EstadoNaFilaIPED : estadosEmExecucao

-- | Fila de onde os workers de cada tipo tiram demandas.
filaDoTipo :: TipoWorker -> EstadoDemanda
filaDoTipo WorkerPA = EstadoNaFilaPA
filaDoTipo WorkerIPED = EstadoNaFilaIPED
