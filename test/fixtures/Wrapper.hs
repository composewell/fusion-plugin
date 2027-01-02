{-# LANGUAGE TemplateHaskellQuotes #-}

-- | A function name in a PermitCalls annotation also stands for the function
-- that its definition wraps.
module Wrapper where

import Data.Word (Word8)
import Foreign.Ptr (Ptr)
import System.IO (Handle, hPutBuf)

import Fusion.Plugin.Types

-- The code calls hPutBuf2. hPutBuf renames hPutBuf1 with a cast, and
-- hPutBuf1 wraps hPutBuf2. hPutBuf is not redundant, although the pattern
-- matches do not have a hit at its calls.
{-# ANN writeHandle (PermitPatternMatches []) #-}
{-# ANN writeHandle (PermitConstructions []) #-}
{-# ANN writeHandle (PermitCalls ['hPutBuf]) #-}
{-# ANN writeHandle (ForbidTypeClasses []) #-}
writeHandle :: Handle -> Ptr Word8 -> Int -> IO ()
writeHandle h buf n = hPutBuf h buf (n + 1)

-- The same hits without the PermitCalls annotation.
{-# ANN writeHandleForbidden (PermitConstructions []) #-}
{-# ANN writeHandleForbidden (ForbidPatternMatches []) #-}
{-# ANN writeHandleForbidden (ForbidTypeClasses []) #-}
writeHandleForbidden :: Handle -> Ptr Word8 -> Int -> IO ()
writeHandleForbidden h buf n = hPutBuf h buf (n + 2)
