{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Garante que os programas executados pelo worker (o .bat, o AutoHotkey, o
-- Physical Analyzer aberto pelo script, o IPED) sejam encerrados junto com ele.
--
-- Sem isso, se o worker fosse encerrado à força no meio de uma demanda, esses
-- programas continuariam rodando; o worker reiniciado ficaria Livre, receberia
-- outra demanda e o script novo derrubaria o anterior no meio (por causa do
-- #SingleInstance Force do main.ahk).
module ProcessosFilhos
  ( encerrarFilhosJuntoComOWorker
  ) where

import Data.Text (Text)
#if !defined(mingw32_HOST_OS)
import System.Environment (lookupEnv)
#endif
#if defined(mingw32_HOST_OS)
import qualified Data.Text as T
import Data.Word (Word32)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Utils (fillBytes)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (pokeByteOff)
#endif

-- | Deve ser chamada no início do programa, antes de executar qualquer coisa.
--
-- Coloca o próprio worker num Job Object do Windows configurado para encerrar
-- todos os seus processos quando o job for fechado. Os processos que o worker
-- inicia entram no job automaticamente, assim como os que eles iniciam. O
-- handle do job nunca é fechado pelo worker: o Windows o fecha quando o worker
-- termina, de qualquer forma (inclusive encerrado pelo Gerenciador de Tarefas),
-- e então encerra o resto.
--
-- Devolve o motivo, se não for possível; o worker funciona mesmo assim, só sem
-- essa proteção.
encerrarFilhosJuntoComOWorker :: IO (Either Text ())

#if defined(mingw32_HOST_OS)

foreign import ccall unsafe "CreateJobObjectW"
  c_CreateJobObjectW :: Ptr () -> Ptr () -> IO (Ptr ())
foreign import ccall unsafe "SetInformationJobObject"
  c_SetInformationJobObject :: Ptr () -> CInt -> Ptr () -> Word32 -> IO CInt
foreign import ccall unsafe "AssignProcessToJobObject"
  c_AssignProcessToJobObject :: Ptr () -> Ptr () -> IO CInt
foreign import ccall unsafe "GetCurrentProcess"
  c_GetCurrentProcess :: IO (Ptr ())
foreign import ccall unsafe "GetLastError"
  c_GetLastError :: IO Word32

encerrarFilhosJuntoComOWorker = do
  job <- c_CreateJobObjectW nullPtr nullPtr
  if job == nullPtr
    then falha "CreateJobObject"
    else do
      configurou <- allocaBytes tamanhoInformacao $ \p -> do
        fillBytes p 0 tamanhoInformacao
        -- BasicLimitInformation.LimitFlags = JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE
        pokeByteOff p 16 (0x2000 :: Word32)
        -- 9 = JobObjectExtendedLimitInformation
        c_SetInformationJobObject job 9 p (fromIntegral tamanhoInformacao)
      if configurou == 0
        then falha "SetInformationJobObject"
        else do
          processo <- c_GetCurrentProcess
          entrou <- c_AssignProcessToJobObject job processo
          if entrou == 0 then falha "AssignProcessToJobObject" else pure (Right ())
  where
    -- sizeof(JOBOBJECT_EXTENDED_LIMIT_INFORMATION) em 64 bits
    tamanhoInformacao = 144
    falha funcao = do
      erro <- c_GetLastError
      pure (Left (funcao <> " falhou com o erro " <> T.pack (show erro)))

#else

-- | Fora do Windows, quem garante isso é o systemd: quando o serviço termina
-- (o worker terminou, de qualquer forma, ou o serviço foi parado), ele encerra
-- todos os processos do cgroup do serviço (KillMode=control-group, o padrão),
-- inclusive os que o IPED inicia. Rodando fora de um serviço (ex.: num
-- terminal), não há essa proteção. O systemd define INVOCATION_ID nos
-- processos dos serviços.
encerrarFilhosJuntoComOWorker = do
  servico <- lookupEnv "INVOCATION_ID"
  pure $ case servico of
    Just (_ : _) -> Right ()
    _ -> Left "o worker não está rodando como serviço do systemd, que encerra os programas junto com ele"

#endif
