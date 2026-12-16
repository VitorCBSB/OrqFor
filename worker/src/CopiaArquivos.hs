{-# LANGUAGE CPP #-}

-- | Cópia de pastas para a pasta compartilhada, com a garantia de que, quando
-- a função retorna, os dados já foram entregues ao servidor.
--
-- Cada arquivo é copiado em blocos (a memória usada não depende do tamanho do
-- arquivo), recebe a data de modificação do original e, no Linux, passa por um
-- fsync depois de fechado: o fsync só retorna quando o servidor confirma a
-- gravação, e não quando os dados ainda estão no cache do sistema. Por fim,
-- o tamanho da cópia é conferido com o do original.
--
-- No Windows não há fsync disponível aqui; as cópias são feitas pelos workers
-- de IPED, que rodam no Linux.
module CopiaArquivos
  ( ResumoCopia (..)
  , copiarArvore
  ) where

import Control.Monad (foldM, unless, when)
import qualified Data.ByteString as BS
import Data.List (sort)
import System.Directory
  ( createDirectoryIfMissing, doesDirectoryExist, getFileSize, getModificationTime, listDirectory
  , setModificationTime )
import System.FilePath ((</>))
import System.IO (Handle, IOMode (ReadMode, WriteMode), withBinaryFile)
#if !defined(mingw32_HOST_OS)
import Control.Exception (bracket)
import System.Posix.IO (OpenMode (ReadOnly), closeFd, defaultFileFlags, openFd)
import System.Posix.Unistd (fileSynchronise)
#endif

import Util (tentar)

-- | O que foi copiado.
data ResumoCopia = ResumoCopia
  { rcArquivos :: Int
  , rcBytes    :: Integer
  }

instance Semigroup ResumoCopia where
  ResumoCopia a b <> ResumoCopia c d = ResumoCopia (a + c) (b + d)

instance Monoid ResumoCopia where
  mempty = ResumoCopia 0 0

-- | Copia o conteúdo da pasta de origem para a de destino, que é criada. Lança
-- uma exceção no primeiro problema: o chamador trata a cópia como tudo ou nada.
copiarArvore :: FilePath -> FilePath -> IO ResumoCopia
copiarArvore origem destino = do
  createDirectoryIfMissing True destino
  nomes <- sort <$> listDirectory origem
  foldM (\acumulado nome -> (acumulado <>) <$> copiarItem (origem </> nome) (destino </> nome)) mempty nomes
  where
    copiarItem o d = do
      ehPasta <- doesDirectoryExist o
      if ehPasta then copiarArvore o d else copiarArquivo o d

copiarArquivo :: FilePath -> FilePath -> IO ResumoCopia
copiarArquivo origem destino = do
  withBinaryFile origem ReadMode $ \entrada ->
    withBinaryFile destino WriteMode (copiarBlocos entrada)
  -- Nem todo compartilhamento aceita mudar a data; a cópia vale mesmo assim
  _ <- tentar (getModificationTime origem >>= setModificationTime destino)
  sincronizar destino
  tamanhoOrigem <- getFileSize origem
  tamanhoDestino <- getFileSize destino
  when (tamanhoOrigem /= tamanhoDestino) $
    ioError (userError ("a cópia de " <> origem <> " tem " <> show tamanhoDestino
                        <> " bytes, e o original tem " <> show tamanhoOrigem))
  pure (ResumoCopia 1 tamanhoDestino)

copiarBlocos :: Handle -> Handle -> IO ()
copiarBlocos entrada saida = do
  bloco <- BS.hGet entrada tamanhoBloco
  unless (BS.null bloco) $ do
    BS.hPut saida bloco
    copiarBlocos entrada saida

tamanhoBloco :: Int
tamanhoBloco = 4 * 1024 * 1024

-- | Só retorna depois de o servidor confirmar a gravação do arquivo.
sincronizar :: FilePath -> IO ()
#if defined(mingw32_HOST_OS)
sincronizar _ = pure ()
#else
sincronizar caminho = bracket (openFd caminho ReadOnly defaultFileFlags) closeFd fileSynchronise
#endif
