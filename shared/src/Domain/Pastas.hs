-- | Estrutura da pasta de cada demanda, comum ao orquestrador e aos workers.
--
-- Cada lado conhece a raiz da pasta de demandas pelo próprio caminho (no
-- worker, o campo "pastaDemandas" do worker.json); entre eles trafegam apenas
-- caminhos relativos a essa raiz ('Domain.Types.CaminhoCompartilhado').
--
-- > <raiz>\<pasta da demanda>\
-- >     2_Processados_Cellebrite\    saída do Physical Analyzer, com o .ufdr
-- >     3_Processados_IPED\          saída do IPED
module Domain.Pastas
  ( subpastaProcessadosPA
  , subpastaProcessadosIPED
  ) where

-- | Saída do Physical Analyzer (campo ReportSubDir do config.ini do script).
subpastaProcessadosPA :: FilePath
subpastaProcessadosPA = "2_Processados_Cellebrite"

-- | Saída do IPED.
subpastaProcessadosIPED :: FilePath
subpastaProcessadosIPED = "3_Processados_IPED"
