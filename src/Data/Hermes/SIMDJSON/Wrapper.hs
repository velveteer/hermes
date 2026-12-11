-- | Contains functions for constructing and working with foreign simdjson instances.
module Data.Hermes.SIMDJSON.Wrapper
  ( allocaValue
  , mkSIMDParser
  , mkSIMDDocument
  , mkSIMDPaddedStr
  , withInputBuffer
  )
where

import Control.Exception (finally, mask_)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Unsafe as Unsafe
import Data.Maybe (fromMaybe)
import qualified Foreign.ForeignPtr as F
import qualified Foreign.Marshal.Alloc as F

import Data.Hermes.SIMDJSON.Bindings
  ( deleteDocumentImpl
  , deleteInputImpl
  , makeDocumentImpl
  , makeInputImpl
  , parserDestroy
  , parserInit
  )
import Data.Hermes.SIMDJSON.Types

mkSIMDParser :: Maybe Int -> IO (F.ForeignPtr SIMDParser)
mkSIMDParser mCap = mask_ $ do
  let maxCap = 4000000000 -- 4GB
  ptr <- parserInit . toEnum $ fromMaybe maxCap mCap
  F.newForeignPtr parserDestroy ptr
{-# INLINE mkSIMDParser #-}

mkSIMDDocument :: IO (F.ForeignPtr SIMDDocument)
mkSIMDDocument = mask_ $ do
  ptr <- makeDocumentImpl
  F.newForeignPtr deleteDocumentImpl ptr
{-# INLINE mkSIMDDocument #-}

mkSIMDPaddedStr :: ByteString -> IO (F.ForeignPtr PaddedString)
mkSIMDPaddedStr input = mask_ $
  Unsafe.unsafeUseAsCStringLen input $ \(cstr, len) -> do
    ptr <- makeInputImpl cstr (fromIntegral len)
    F.newForeignPtr deleteInputImpl ptr
{-# INLINE mkSIMDPaddedStr #-}

withInputBuffer :: ByteString -> (InputBuffer -> IO a) -> IO a
withInputBuffer bs f = do
  pStr <- mkSIMDPaddedStr bs
  -- Free the copy now rather than waiting for a GC to run the finalizer.
  F.withForeignPtr pStr (f . InputBuffer) `finally` F.finalizeForeignPtr pStr
{-# INLINE withInputBuffer #-}

-- | Room for a value or any type reused in its place. Checked in cbits/lib.cpp.
allocaValue :: (Value -> IO a) -> IO a
allocaValue f = F.allocaBytes 32 $ \val -> f (Value val)
{-# INLINE allocaValue #-}
