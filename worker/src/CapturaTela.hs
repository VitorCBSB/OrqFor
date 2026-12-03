{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Captura da tela inteira em PNG, para inspecionar depois o que estava na
-- tela quando um programa falhou.
--
-- A captura só mostra a tela se a sessão estiver em uso: com a tela bloqueada ou
-- a sessão desconectada, ela falha ou sai preta.
module CapturaTela
  ( capturarTela
  ) where

import Data.Text (Text)
#if defined(mingw32_HOST_OS)
import Codec.Picture (PixelRGB8 (..), generateImage, writePng)
import qualified Control.Exception as EX
import qualified Data.ByteString as BS
import qualified Data.ByteString.Unsafe as BSU
import qualified Data.Text as T
import Data.Word (Word16, Word32)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Utils (fillBytes)
import Foreign.Ptr (Ptr, castPtr, nullPtr)
import Foreign.Storable (pokeByteOff)
#endif

-- | Grava no arquivo informado a tela virtual (todos os monitores), em pixels
-- físicos. Em caso de problema, devolve o motivo.
capturarTela :: FilePath -> IO (Either Text ())

#if defined(mingw32_HOST_OS)

type HDC = Ptr ()
type HBITMAP = Ptr ()

foreign import ccall unsafe "GetSystemMetrics"
  c_GetSystemMetrics :: CInt -> IO CInt
foreign import ccall unsafe "GetDC"
  c_GetDC :: Ptr () -> IO HDC
foreign import ccall unsafe "ReleaseDC"
  c_ReleaseDC :: Ptr () -> HDC -> IO CInt
foreign import ccall unsafe "CreateCompatibleDC"
  c_CreateCompatibleDC :: HDC -> IO HDC
foreign import ccall unsafe "DeleteDC"
  c_DeleteDC :: HDC -> IO CInt
foreign import ccall unsafe "CreateCompatibleBitmap"
  c_CreateCompatibleBitmap :: HDC -> CInt -> CInt -> IO HBITMAP
foreign import ccall unsafe "SelectObject"
  c_SelectObject :: HDC -> Ptr () -> IO (Ptr ())
foreign import ccall unsafe "DeleteObject"
  c_DeleteObject :: Ptr () -> IO CInt
foreign import ccall unsafe "BitBlt"
  c_BitBlt :: HDC -> CInt -> CInt -> CInt -> CInt -> HDC -> CInt -> CInt -> Word32 -> IO CInt
foreign import ccall unsafe "GetDIBits"
  c_GetDIBits :: HDC -> HBITMAP -> Word32 -> Word32 -> Ptr () -> Ptr () -> Word32 -> IO CInt
foreign import ccall unsafe "GetLastError"
  c_GetLastError :: IO Word32

capturarTela arquivo = do
  -- Tela virtual: SM_XVIRTUALSCREEN, SM_YVIRTUALSCREEN, SM_CXVIRTUALSCREEN, SM_CYVIRTUALSCREEN.
  -- O worker é ciente de DPI ('SessaoGrafica.prepararLeituraDaTela'), então os
  -- valores são em pixels físicos.
  [x, y, largura, altura] <- mapM c_GetSystemMetrics [76, 77, 78, 79]
  if largura <= 0 || altura <= 0
    then pure (Left "não foi possível obter o tamanho da tela")
    else do
      r <- EX.try (capturar x y largura altura) :: IO (Either EX.SomeException (Either Text ()))
      pure $ either (\e -> Left ("erro na captura: " <> T.pack (show e))) id r
  where
    capturar x y largura altura =
      EX.bracket (c_GetDC nullPtr) (c_ReleaseDC nullPtr) $ \tela ->
      EX.bracket (c_CreateCompatibleDC tela) c_DeleteDC $ \memoria ->
      EX.bracket (c_CreateCompatibleBitmap tela largura altura) c_DeleteObject $ \bitmap -> do
        anterior <- c_SelectObject memoria bitmap
        -- SRCCOPY | CAPTUREBLT (inclui janelas sobrepostas em camadas)
        copiou <- c_BitBlt memoria 0 0 largura altura tela x y (0x00CC0020 + 0x40000000)
        erroCopia <- c_GetLastError
        _ <- c_SelectObject memoria anterior
        if copiou == 0
          then pure (Left ("a cópia da tela falhou (erro " <> T.pack (show erroCopia)
                           <> "; tela bloqueada ou sessão desconectada?)"))
          else do
            let l = fromIntegral largura
                a = fromIntegral altura
                tamanho = l * a * 4
            allocaBytes 44 $ \info -> allocaBytes tamanho $ \pixels -> do
              -- BITMAPINFOHEADER: 32 bits por pixel (BGRA), de cima para baixo
              fillBytes info 0 44
              pokeByteOff info 0 (40 :: Word32)
              pokeByteOff info 4 largura
              pokeByteOff info 8 (negate altura)
              pokeByteOff info 12 (1 :: Word16)
              pokeByteOff info 14 (32 :: Word16)
              linhas <- c_GetDIBits memoria bitmap 0 (fromIntegral altura) pixels info 0
              if linhas == 0
                then pure (Left "não foi possível ler os pixels da tela")
                else do
                  bytes <- BS.packCStringLen (castPtr pixels, tamanho)
                  let componente o = BSU.unsafeIndex bytes o
                      imagem = generateImage
                        (\px py -> let o = (py * l + px) * 4
                                   in PixelRGB8 (componente (o + 2)) (componente (o + 1)) (componente o))
                        l a
                  writePng arquivo imagem
                  pure (Right ())

#else

capturarTela _ = pure (Left "a captura de tela só existe no Windows")

#endif
