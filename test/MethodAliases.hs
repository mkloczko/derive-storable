{-# LANGUAGE CPP, DeriveGeneric #-}
{-# LANGUAGE DataKinds, TypeFamilies #-}
#if __GLASGOW_HASKELL__ >= 904
{-# LANGUAGE FlexibleContexts #-}
#endif
{-# OPTIONS_GHC -dcore-lint #-}
module Main where

import Control.Monad (unless)
import Data.Word
import Foreign.Marshal.Alloc (allocaBytesAligned)
import Foreign.Ptr (Ptr)
import Foreign.Storable.Generic
import GHC.Generics (Generic)
#ifdef GSTORABLE_SUMTYPES
import Data.Proxy (Proxy(..))
import Foreign.Storable.Generic.Internal (chSizeOf)
#endif

-- Keep these aliases in the instance module and free of arguments.
-- On GHC 8.2 through 8.6 this exposed a Core Lint error when the
-- simplifier inlined the sum-type dispatch methods too early.
data Record = Record Word8 Word32 deriving (Eq, Generic)
instance GStorable Record

recordSize, recordAlignment :: Record -> Int
recordSize = sizeOf
recordAlignment = alignment

readRecord :: Ptr b -> Int -> IO Record
readRecord = peekByteOff

writeRecord :: Ptr b -> Int -> Record -> IO ()
writeRecord = pokeByteOff

#ifdef GSTORABLE_SUMTYPES
-- Keep this helper polymorphic and let GHC infer the constraints.
-- Through GHC 9.2 the original API supports it without FlexibleContexts.
productSize x = chSizeOf (Proxy :: Proxy 'False) x

data Choice = Small Word16 | Large Record deriving (Eq, Generic)
instance GStorable Choice

choiceSize, choiceAlignment :: Choice -> Int
choiceSize = sizeOf
choiceAlignment = alignment

readChoice :: Ptr b -> Int -> IO Choice
readChoice = peekByteOff

writeChoice :: Ptr b -> Int -> Choice -> IO ()
writeChoice = pokeByteOff
#endif

main :: IO ()
main = allocaBytesAligned 20 4 $ \p -> do
    let x = Record 3 0x11223344
    unless (recordSize x == 8 && recordAlignment x == 4) (fail "record layout")
    writeRecord p 4 x
    y <- readRecord p 4
    unless (x == y) (fail "record round trip")
#ifdef GSTORABLE_SUMTYPES
    unless (productSize x == recordSize x) (fail "explicit product layout")
    let check value = do
            unless (choiceSize value == 12 && choiceAlignment value == 4) (fail "sum layout")
            writeChoice p 4 value
            result <- readChoice p 4
            unless (result == value) (fail "sum round trip")
    check (Small 21)
    check (Large x)
#endif
