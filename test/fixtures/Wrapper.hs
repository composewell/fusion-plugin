{-# LANGUAGE TemplateHaskellQuotes #-}

-- | A function name in a Permit list also stands for the function that its
-- definition wraps.
module Wrapper where

import Data.Word (Word8)
import Foreign.Ptr (Ptr)
import System.IO (Handle, hPutBuf)

import Fusion.Plugin.Types

-- The code calls hPutBuf2. hPutBuf renames hPutBuf1 with a cast, and
-- hPutBuf1 wraps hPutBuf2.
{-# ANN writeHandle (PermitConstructions ['hPutBuf]) #-}
writeHandle :: Handle -> Ptr Word8 -> Int -> IO ()
writeHandle h buf n = hPutBuf h buf (n + 1)

-- The same hits without the function in the Permit list.
{-# ANN writeHandleForbidden (PermitConstructions []) #-}
writeHandleForbidden :: Handle -> Ptr Word8 -> Int -> IO ()
writeHandleForbidden h buf n = hPutBuf h buf (n + 2)
