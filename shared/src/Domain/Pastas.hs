-- | Estrutura da pasta de cada demanda, comum ao orquestrador e aos workers.
--
-- Cada lado conhece a raiz da pasta de demandas pelo próprio caminho (no
-- worker, o campo "pastaDemandas" do worker.json); entre eles trafegam apenas
-- caminhos relativos a essa raiz ('Domain.Types.CaminhoCompartilhado').
--
-- > <raiz>\<pasta da demanda>\
-- >     2_Processados_Cellebrite\    saída do Physical Analyzer, com o .ufdr
-- >     3_Processados_IPED\          saída do IPED
-- >     Dados_Processados.7z         as duas pastas acima, compactadas com senha
-- >     Dados_Processados.7z.sha256  o hash SHA-256 do .7z
-- >     Dados_Processados_senha.txt  a senha do .7z
module Domain.Pastas
  ( subpastaProcessadosPA
  , subpastaProcessadosIPED
  , arquivoCompactado
  , arquivoSenhaCompactado
  ) where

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
