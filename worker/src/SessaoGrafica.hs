{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Verifica se a sessão gráfica em que o worker roda permite automação de
-- interface (AutoHotkey). Ela não permite quando:
--
-- * o worker roda na sessão 0 (sessão de serviços, sem área de trabalho);
-- * a sessão não está ativa (ex.: desconectada porque a conexão de área de
--   trabalho remota foi fechada);
-- * a área de trabalho do usuário não está em primeiro plano (tela bloqueada,
--   proteção de tela com senha, tela do Ctrl+Alt+Del ou do UAC);
-- * a resolução ou a escala da tela diferem das exigidas (as imagens e os
--   deslocamentos de clique do script são calibrados para elas).
module SessaoGrafica
  ( SituacaoSessao (..)
  , RequisitosTela (..)
  , prepararLeituraDaTela
  , verificarSessaoGrafica
  ) where

import Data.Text (Text)
#if defined(mingw32_HOST_OS)
import qualified Data.Text as T
import Data.Word (Word16, Word32, Word64)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (alloca, allocaBytes)
import Foreign.Marshal.Utils (fillBytes)
import Foreign.Ptr (Ptr, castPtr, intPtrToPtr, nullPtr)
import Foreign.Storable (peek, peekByteOff, pokeByteOff)
#endif

data SituacaoSessao
  = SessaoUtilizavel
  | SessaoInutilizavel Text  -- ^ com o motivo, para log e para o orquestrador
  deriving (Show, Eq)

-- | O que a tela precisa ter, além de uma sessão utilizável. Nothing = não verificar.
data RequisitosTela = RequisitosTela
  { reqResolucao :: Maybe (Int, Int)  -- ^ largura e altura, em pixels físicos
  , reqEscala    :: Maybe Int         -- ^ escala em porcentagem (ex.: 100, 125)
  } deriving (Show, Eq)

-- | Deve ser chamada uma vez, no início do programa. Declara o processo ciente
-- de DPI por monitor: sem isso o Windows informa sempre 96 DPI (100%) a ele,
-- qualquer que seja a escala real. Afeta só este processo, não os programas
-- que ele executa.
prepararLeituraDaTela :: IO ()

-- | Verifica a sessão e os requisitos da tela.
verificarSessaoGrafica :: RequisitosTela -> IO SituacaoSessao

#if defined(mingw32_HOST_OS)

foreign import ccall unsafe "GetCurrentProcessId"
  c_GetCurrentProcessId :: IO Word32
foreign import ccall unsafe "ProcessIdToSessionId"
  c_ProcessIdToSessionId :: Word32 -> Ptr Word32 -> IO CInt
foreign import ccall unsafe "WTSQuerySessionInformationW"
  c_WTSQuerySessionInformationW :: Ptr () -> Word32 -> CInt -> Ptr (Ptr ()) -> Ptr Word32 -> IO CInt
foreign import ccall unsafe "WTSFreeMemory"
  c_WTSFreeMemory :: Ptr () -> IO ()
foreign import ccall unsafe "OpenInputDesktop"
  c_OpenInputDesktop :: Word32 -> CInt -> Word32 -> IO (Ptr ())
foreign import ccall unsafe "SwitchDesktop"
  c_SwitchDesktop :: Ptr () -> IO CInt
foreign import ccall unsafe "CloseDesktop"
  c_CloseDesktop :: Ptr () -> IO CInt
foreign import ccall unsafe "EnumDisplaySettingsW"
  c_EnumDisplaySettingsW :: Ptr () -> Word32 -> Ptr () -> IO CInt
foreign import ccall unsafe "SetProcessDpiAwarenessContext"
  c_SetProcessDpiAwarenessContext :: Ptr () -> IO CInt
foreign import ccall unsafe "GetThreadDpiAwarenessContext"
  c_GetThreadDpiAwarenessContext :: IO (Ptr ())
foreign import ccall unsafe "GetAwarenessFromDpiAwarenessContext"
  c_GetAwarenessFromDpiAwarenessContext :: Ptr () -> IO CInt
-- O POINT (dois LONGs, 8 bytes) é passado por valor; na convenção de chamada
-- do Windows x64, uma estrutura de 8 bytes vai num registrador como inteiro.
foreign import ccall unsafe "MonitorFromPoint"
  c_MonitorFromPoint :: Word64 -> Word32 -> IO (Ptr ())
foreign import ccall unsafe "GetDpiForMonitor"
  c_GetDpiForMonitor :: Ptr () -> CInt -> Ptr Word32 -> Ptr Word32 -> IO CInt
foreign import ccall unsafe "GetLastError"
  c_GetLastError :: IO Word32

-- DPI_AWARENESS_CONTEXT_PER_MONITOR_AWARE_V2. Falha (sem efeito) se o processo
-- já tiver uma configuração de DPI; 'escalaAtual' confere o resultado.
prepararLeituraDaTela = () <$ c_SetProcessDpiAwarenessContext (intPtrToPtr (-4))

verificarSessaoGrafica requisitos = do
  mSessao <- sessaoDoProcesso
  case mSessao of
    Left erro -> pure (falhaNaVerificacao "ProcessIdToSessionId" erro)
    Right 0 -> pure $ SessaoInutilizavel
      "o worker está na sessão 0 (sessão de serviços, sem área de trabalho); ele precisa rodar \
      \na sessão do usuário, por exemplo por uma tarefa agendada \"ao fazer logon\""
    Right sessao -> do
      mEstado <- estadoDaConexao sessao
      case mEstado of
        Left erro -> pure (falhaNaVerificacao "WTSQuerySessionInformation" erro)
        Right 0 -> do  -- 0 = WTSActive
          areaDeTrabalho <- verificarAreaDeTrabalho
          resolucao <- verificarResolucao (reqResolucao requisitos)
          escala <- verificarEscala (reqEscala requisitos)
          -- O primeiro problema encontrado, na ordem acima
          pure $ case filter (/= SessaoUtilizavel) [areaDeTrabalho, resolucao, escala] of
            (problema : _) -> problema
            [] -> SessaoUtilizavel
        Right estado -> pure $ SessaoInutilizavel $
          "a sessão " <> T.pack (show sessao) <> " está " <> nomeDoEstado estado
            <> "; a automação exige uma sessão ativa (ao encerrar um acesso remoto, devolva \
               \a sessão ao console com tscon em vez de apenas fechar a janela)"

-- | Id da sessão do processo atual.
sessaoDoProcesso :: IO (Either Word32 Word32)
sessaoDoProcesso = do
  pid <- c_GetCurrentProcessId
  alloca $ \pSessao -> do
    ok <- c_ProcessIdToSessionId pid pSessao
    if ok /= 0 then Right <$> peek pSessao else Left <$> c_GetLastError

-- | Estado de conexão da sessão (WTS_CONNECTSTATE_CLASS).
estadoDaConexao :: Word32 -> IO (Either Word32 CInt)
estadoDaConexao sessao =
  alloca $ \pBuffer -> alloca $ \pTamanho -> do
    -- servidor local (NULL) e classe WTSConnectState (8)
    ok <- c_WTSQuerySessionInformationW nullPtr sessao 8 pBuffer pTamanho
    if ok == 0
      then Left <$> c_GetLastError
      else do
        buffer <- peek pBuffer
        estado <- peek (castPtr buffer :: Ptr CInt)
        c_WTSFreeMemory buffer
        pure (Right estado)

-- | Com a sessão ativa, confere se a área de trabalho do usuário é a que recebe
-- a entrada. Com a tela bloqueada (ou o Ctrl+Alt+Del/UAC aberto), a área de
-- trabalho de entrada é a segura, e abri-la ou ativá-la falha.
verificarAreaDeTrabalho :: IO SituacaoSessao
verificarAreaDeTrabalho = do
  desktop <- c_OpenInputDesktop 0 0 desktopSwitchDesktop
  if desktop == nullPtr
    then pure bloqueada
    else do
      ativou <- c_SwitchDesktop desktop
      _ <- c_CloseDesktop desktop
      pure (if ativou /= 0 then SessaoUtilizavel else bloqueada)
  where
    desktopSwitchDesktop = 0x0100
    bloqueada = SessaoInutilizavel
      "a área de trabalho do usuário não está em primeiro plano (tela bloqueada, proteção de \
      \tela com senha ou tela do Ctrl+Alt+Del/UAC aberta)"

-- | Confere a resolução da tela principal, se uma for exigida.
verificarResolucao :: Maybe (Int, Int) -> IO SituacaoSessao
verificarResolucao Nothing = pure SessaoUtilizavel
verificarResolucao (Just exigida) = do
  atual <- resolucaoAtual
  pure $ case atual of
    Nothing -> SessaoInutilizavel
      "não foi possível ler a resolução da tela (EnumDisplaySettings falhou)"
    Just r | r == exigida -> SessaoUtilizavel
    Just r -> SessaoInutilizavel $
      "a resolução da tela é " <> exibir r <> ", mas a automação exige " <> exibir exigida
        <> " (campo \"resolucao\" do worker.json)"
  where
    exibir (l, a) = T.pack (show l) <> "x" <> T.pack (show a)

-- | Resolução atual da tela principal em pixels físicos, independente da escala
-- do Windows (é o que o AutoHotkey enxerga em A_ScreenWidth/A_ScreenHeight).
resolucaoAtual :: IO (Maybe (Int, Int))
resolucaoAtual =
  allocaBytes tamanhoDevMode $ \p -> do
    fillBytes p 0 tamanhoDevMode
    pokeByteOff p 68 (fromIntegral tamanhoDevMode :: Word16)   -- dmSize
    -- dispositivo NULL = tela principal; 0xFFFFFFFF = ENUM_CURRENT_SETTINGS
    ok <- c_EnumDisplaySettingsW nullPtr 0xFFFFFFFF p
    if ok == 0
      then pure Nothing
      else do
        largura <- peekByteOff p 172 :: IO Word32   -- dmPelsWidth
        altura <- peekByteOff p 176 :: IO Word32    -- dmPelsHeight
        pure (Just (fromIntegral largura, fromIntegral altura))
  where
    tamanhoDevMode = 220   -- sizeof(DEVMODEW)

-- | Confere a escala da tela principal, se uma for exigida.
verificarEscala :: Maybe Int -> IO SituacaoSessao
verificarEscala Nothing = pure SessaoUtilizavel
verificarEscala (Just exigida) = do
  atual <- escalaAtual
  pure $ case atual of
    Left motivo -> SessaoInutilizavel ("não foi possível ler a escala da tela (" <> motivo <> ")")
    Right e | e == exigida -> SessaoUtilizavel
    Right e -> SessaoInutilizavel $
      "a escala da tela é " <> T.pack (show e) <> "%, mas a automação exige " <> T.pack (show exigida)
        <> "% (campo \"escala\" do worker.json; ajuste em Configurações > Sistema > Tela)"

-- | Escala efetiva do monitor principal, em porcentagem (96 DPI = 100%).
escalaAtual :: IO (Either Text Int)
escalaAtual = do
  -- Sem a preparação, o valor lido seria sempre 96 DPI, e a verificação
  -- aprovaria qualquer escala.
  consciencia <- c_GetThreadDpiAwarenessContext >>= c_GetAwarenessFromDpiAwarenessContext
  if consciencia <= 0
    then pure (Left "o processo não está configurado como ciente de DPI")
    else do
      -- O monitor principal é o que contém a origem (0, 0); 1 = MONITOR_DEFAULTTOPRIMARY
      monitor <- c_MonitorFromPoint 0 1
      alloca $ \pX -> alloca $ \pY -> do
        resultado <- c_GetDpiForMonitor monitor 0 pX pY   -- 0 = MDT_EFFECTIVE_DPI
        if resultado /= 0
          then pure (Left ("GetDpiForMonitor falhou com o código " <> T.pack (show resultado)))
          else do
            dpi <- peek pX
            pure (Right (round (fromIntegral dpi * 100 / 96 :: Double)))

nomeDoEstado :: CInt -> Text
nomeDoEstado estado = case estado of
  1 -> "conectada, mas sem usuário com logon"
  2 -> "em processo de conexão"
  3 -> "sendo espelhada (shadow)"
  4 -> "desconectada"
  5 -> "ociosa"
  6 -> "aguardando conexões"
  7 -> "sendo reiniciada"
  8 -> "inativa por erro"
  9 -> "inicializando"
  _ -> "em um estado desconhecido (" <> T.pack (show estado) <> ")"

-- | Se a própria verificação falhar, o worker se declara indisponível: é
-- preferível não receber demandas a falhar todas elas.
falhaNaVerificacao :: Text -> Word32 -> SituacaoSessao
falhaNaVerificacao funcao erro = SessaoInutilizavel $
  "não foi possível verificar a sessão gráfica (" <> funcao <> " falhou com o erro "
    <> T.pack (show erro) <> ")"

#else

-- | Fora do Windows não há o que verificar; existe só para o projeto compilar
-- em qualquer sistema (ex.: cabal build all na máquina Linux do orquestrador).
prepararLeituraDaTela = pure ()
verificarSessaoGrafica _ = pure SessaoUtilizavel

#endif
