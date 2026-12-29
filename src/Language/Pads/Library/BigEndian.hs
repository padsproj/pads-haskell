{-# LANGUAGE TemplateHaskell, QuasiQuotes, DeriveDataTypeable, ScopedTypeVariables, MultiParamTypeClasses,
    FlexibleInstances, TypeSynonymInstances, UndecidableInstances #-}
{-# OPTIONS_HADDOCK prune, ignore-exports #-}
{-|
  Module      : Language.Pads.Library.BigEndian
  Description : Support for parsing of big endian data
  Copyright   : (c) 2011
                Kathleen Fisher <kathleen.fisher@gmail.com>
                John Launchbury <john.launchbury@gmail.com>
  License     : MIT
  Maintainer  : Karl Cronburg <karl@cs.tufts.edu>
  Stability   : experimental

-}
module Language.Pads.Library.BigEndian where

import Language.Pads.Padsc
import Language.Pads.Library.BinaryUtilities

import qualified Data.Int
import qualified Data.Word
import Data.ByteString as B

-- * Signed Integers

-- | type Int8 : 8-bit, signed integers
type Int8 = Data.Int.Int8
[pads| obtain Int8 from Bytes 1 using <|(bToi8sbh,i8Tobsbh)|> |]
-- | From one byte to a signed number.
bToi8sbh :: Span -> (Bytes, Base_md) -> (Data.Int.Int8, Base_md)
bToi8sbh p (bytes,md) = (fromIntegral (bytes `B.index` 0), md)
-- | From a signed number to one byte.
i8Tobsbh (i,md) = (B.singleton (fromIntegral i), md)

-- | Generator for any Int8.
int8_genM :: PadsGen st Int8
int8_genM = randNum


-- | type Int16 : signed byte high, 16-bit, signed integers
type Int16 = Data.Int.Int16
[pads|  obtain Int16 from Bytes 2 using <| (bToi16sbh,i16sbhTob) |> |]
-- | From two bytes, most significant byte first to a signed number.
bToi16sbh p (bs,md) = (bytesToInt16 SBH bs, md)
-- | From a signed number to two bytes, most significant byte first.
i16sbhTob (i,md) = (int16ToBytes SBH i, md)

-- | Generator for any Int16.
int16_genM :: PadsGen st Int16
int16_genM = randNum


-- | type Int32 : signed byte high, 32-bit, signed integers
type Int32 = Data.Int.Int32
[pads| obtain Int32 from Bytes 4 using <| (bToi32sbh,i32sbhTob) |> |]
-- | From four bytes, most significant byte first to a signed number.
bToi32sbh p (bs,md) = (bytesToInt32 SBH bs, md)
-- | From a signed number to four bytes, most significant byte first.
i32sbhTob (i,md) = (int32ToBytes SBH i, md)

-- | Generator for any Int32.
int32_genM :: PadsGen st Int32
int32_genM = randNum


-- * Unsigned Integers (aka Words)

-- | type Word8 : signed byte high, 8-bit, unsigned integers
type Word8 = Data.Word.Word8
[pads| obtain Word8 from Bytes 1 using <|(bTow8,w8Tob)|> |]
-- | From one byte to an unsigned number.
bTow8 p (bytes,md) = (bytes `B.index` 0, md)
-- | From an unsigned number to one byte.
w8Tob (i,md) = (B.singleton i, md)

-- | Generator for any Word8.
word8_genM :: PadsGen st Word8
word8_genM = randNum


-- | type Word16 : signed byte high, 16-bit, unsigned integers
type Word16 = Data.Word.Word16
[pads| obtain Word16 from Bytes 2 using <| (bTow16sbh,w16sbhTob) |> |]
-- | From two bytes, most significant byte first to an unsigned number.
bTow16sbh p (bs,md) = (bytesToWord16 SBH bs, md)
-- | From an unsigned number to two bytes, most significant byte first.
w16sbhTob (i,md) = (word16ToBytes SBH i, md)

-- | Generator for any Word16.
word16_genM :: PadsGen st Word16
word16_genM = randNum


-- | type Word32 : signed byte high, 32-bit, unsigned integers
type Word32 = Data.Word.Word32
[pads| obtain Word32 from Bytes 4 using <| (bTow32sbh,w32sbhTob) |> |]
-- | From four bytes, most significant byte first to an unsigned number.
bTow32sbh p (bs,md) = (bytesToWord32 SBH bs, md)
-- | From an unsigned number to four bytes, most significant byte first.
w32sbhTob (i,md) = (word32ToBytes SBH i, md)

-- | Generator for any Word32.
word32_genM :: PadsGen st Word32
word32_genM = randNum
