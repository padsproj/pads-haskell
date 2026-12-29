{-# LANGUAGE TypeFamilies, GeneralizedNewtypeDeriving, TemplateHaskell, ScopedTypeVariables,
             MultiParamTypeClasses, DeriveDataTypeable, TypeSynonymInstances,
             FlexibleInstances, UndecidableInstances, DeriveLift #-}
{-# OPTIONS_HADDOCK prune #-}
{-|
  Module      : Language.Pads.CoreBaseTypes
  Description : Core Pads base types with parsers
  Copyright   : (c) 2011
                Kathleen Fisher <kathleen.fisher@gmail.com>
                John Launchbury <john.launchbury@gmail.com>
  License     : MIT
  Maintainer  : Karl Cronburg <karl@cs.tufts.edu>
  Stability   : experimental

-}
module Language.Pads.CoreBaseTypes where

import Language.Pads.Generic
import Language.Pads.MetaData
import Language.Pads.PadsParser
import Language.Pads.RegExp
import Data.Maybe

import qualified Language.Pads.Source as S
import qualified Language.Pads.Errors as E
import qualified Data.ByteString as B
import           Data.ByteString.Internal
import qualified Data.ByteString.Char8 as C

import Language.Pads.PadsPrinter
import Language.Pads.Generation

import Language.Haskell.TH as TH
import Language.Haskell.TH.Syntax (Lift)
import Data.Data
import qualified Data.Map as M
import qualified Data.List as List
import Data.Word
import Data.Char as Char
import Data.Int
import Data.Bits

import Text.PrettyPrint.Mainland as PP
import Text.PrettyPrint.Mainland.Class

import Control.Monad
import Control.Monad.Reader
import System.IO.Unsafe (unsafePerformIO)


-- | Metadata type for a PADS Char
type Char_md = Base_md

-- | Monadic parser for a PADS Char
char_parseM :: PadsParser (Char, Base_md)
char_parseM  =
  handleEOF def "Char" $
  handleEOR def "Char" $ do
    c <- takeHeadP
    returnClean c

-- | Default value inserted by the parser for a PADS Char
char_def :: Char
char_def = 'X'

type instance PadsArg Char = ()
type instance Meta Char = Base_md
instance Pads1 () Char Base_md where
  parsePP1 () = char_parseM
  printFL1 () = char_printFL
  def1 () = char_def

-- | Printer for a PADS Char
char_printFL :: PadsPrinter (Char, md)
char_printFL (c,bmd) = addString [c]

-- | Generator of random values for a PADS Char
char_genM :: PadsGen st Char
char_genM = randLetter

-- | A PADS Char as literal data
char_serialize :: Char -> CList
char_serialize c = toCL [CharChunk c]

---------------------------------------------

-- | One bit as a 'Bool': 1 is 'True'.
type BitBool = Bool
-- | Metadata type for a PADS BitBool
type BitBool_md = Base_md

-- | Monadic parser for a PADS BitBool
bitBool_parseM :: PadsParser (BitBool, Base_md)
bitBool_parseM =
    handleEOF False "BitBool" $
    handleEOR False "BitBool" $ do
        b <- takeBits8P 1
        returnClean (b == 1)

-- | Default value inserted by the parser for a PADS BitBool
bitBool_def = False

-- | Printer for a PADS BitBool
bitBool_printFL :: PadsPrinter (BitBool, md)
bitBool_printFL (bb,bbmd) = fshow bb

-- | Generator of random values for a PADS BitBool
bitBool_genM :: PadsGen st BitBool
bitBool_genM = randElem [False,True]

-- | A PADS BitBool as literal data
bitBool_serialize :: BitBool -> CList
bitBool_serialize b = toCL [BinaryChunk ((fromIntegral . fromEnum) b) 1]

-- type instance PadsArg Bool = ()
-- type instance Meta Bool = Base_md
-- instance Pads1 () Bool Base_md where
--     parsePP1 () = bitBool_parseM
--     printFL1 () = bitBool_printFL
--     def1 () = bitBool_def

-----------------------------------------------------------------

-- | An unsigned number with the given number of bits, most significant bit
-- first.
type BitField = Integer
-- | Metadata type for a PADS BitField
type BitField_md = Base_md

-- | Monadic parser for a PADS BitField
bitField_parseM :: Integral a => a -> PadsParser (BitField, Base_md)
bitField_parseM x =
    if   x < 0
    then returnError def (E.BitWidthError 0 (fromIntegral x))
    else handleEOF 0 "BitField" $
         handleEOR 0 "BitField" $ do
             b <- takeBitsP x
             returnClean b

-- | Default value inserted by the parser for a PADS BitField
bitField_def :: a -> BitField
bitField_def _ = 0

-- | Printer for a PADS BitField
bitField_printFL :: Integral a => a -> PadsPrinter (BitField, md)
bitField_printFL _ (x, xmd) = fshow x

-- | Generator of random values for a PADS BitField
bitField_genM :: Integral a => a -> PadsGen st BitField
bitField_genM x = randIntegerBound (2^x - 1)

-- | A PADS BitField as literal data
bitField_serialize :: Integral a => a -> BitField -> CList
bitField_serialize b v = toCL [BinaryChunk v (fromIntegral b)]


-- | An unsigned number with the given number of bits, from 1 to 8.
type Bits8 = Word8
-- | Metadata type for a PADS Bits8
type Bits8_md = Base_md

-- | Monadic parser for a PADS Bits8
bits8_parseM :: Integral a => a -> PadsParser (Bits8, Base_md)
bits8_parseM x =
    if   x < 1 || x > 8
    then returnError 0 (E.BitWidthError 8 (fromIntegral x))
    else handleEOF 0 "Bits8" $
         handleEOR 0 "Bits8" $ do
             b <- takeBits8P x
             returnClean b

-- | Default value inserted by the parser for a PADS Bits8
bits8_def :: a -> Bits8
bits8_def _ = 0

-- | Printer for a PADS Bits8
bits8_printFL  :: Integral a => a -> PadsPrinter (Bits8, md)
bits8_printFL  _ (x, xmd) = fshow x

-- | Generator of random values for a PADS Bits8
bits8_genM :: Integral a => a -> PadsGen st Bits8
bits8_genM x = randNumBound (2^x - 1)

-- | A PADS Bits8 as literal data
bits8_serialize :: Int -> Bits8 -> CList
bits8_serialize b v = toCL [BinaryChunk (fromIntegral v) b]


-- | An unsigned number with the given number of bits, from 1 to 16.
type Bits16 = Word16
-- | Metadata type for a PADS Bits16
type Bits16_md = Base_md

-- | Monadic parser for a PADS Bits16
bits16_parseM :: Integral a => a -> PadsParser (Bits16, Base_md)
bits16_parseM x =
    if   x < 1 || x > 16
    then returnError 0 (E.BitWidthError 16 (fromIntegral x))
    else handleEOF 0 "Bits16" $
         handleEOR 0 "Bits16" $ do
             b <- takeBits16P x
             returnClean b

-- | Default value inserted by the parser for a PADS Bits16
bits16_def :: a -> Bits16
bits16_def _ = 0

-- | Printer for a PADS Bits16
bits16_printFL :: Integral a => a -> PadsPrinter (Bits16, md)
bits16_printFL _ (x, xmd) = fshow x

-- | Generator of random values for a PADS Bits16
bits16_genM :: Integral a => a -> PadsGen st Bits16
bits16_genM x = randNumBound (2^x - 1)

-- | A PADS Bits16 as literal data
bits16_serialize :: Int -> Bits16 -> CList
bits16_serialize b v = toCL [BinaryChunk (fromIntegral v) b]


-- | An unsigned number with the given number of bits, from 1 to 32.
type Bits32 = Word32
-- | Metadata type for a PADS Bits32
type Bits32_md = Base_md

-- | Monadic parser for a PADS Bits32
bits32_parseM :: Integral a => a -> PadsParser (Bits32, Base_md)
bits32_parseM x =
    if   x < 1 || x > 32
    then returnError 0 (E.BitWidthError 32 (fromIntegral x))
    else handleEOF 0 "Bits32" $
         handleEOR 0 "Bits32" $ do
             b <- takeBits32P x
             returnClean b

-- | Default value inserted by the parser for a PADS Bits32
bits32_def :: a -> Bits32
bits32_def _ = 0

-- | Printer for a PADS Bits32
bits32_printFL :: Integral a => a -> PadsPrinter (Bits32, md)
bits32_printFL _ (x, xmd) = fshow x

-- | Generator of random values for a PADS Bits32
bits32_genM :: Integral a => a -> PadsGen st Bits32
bits32_genM x = randNumBound (2^x - 1)

-- | A PADS Bits32 as literal data
bits32_serialize :: Int -> Bits32 -> CList
bits32_serialize b v = toCL [BinaryChunk (fromIntegral v) b]


-- | An unsigned number with the given number of bits, from 1 to 64.
type Bits64 = Word64
-- | Metadata type for a PADS Bits64
type Bits64_md = Base_md

-- | Monadic parser for a PADS Bits64
bits64_parseM :: Integral a => a -> PadsParser (Bits64, Base_md)
bits64_parseM x =
    if   x < 1 || x > 64
    then returnError 0 (E.BitWidthError 64 (fromIntegral x))
    else handleEOF 0 "Bits64" $
         handleEOR 0 "Bits64" $ do
             b <- takeBits64P x
             returnClean b

-- | Default value inserted by the parser for a PADS Bits64
bits64_def :: a -> Bits64
bits64_def _ = 0

-- | Printer for a PADS Bits64
bits64_printFL :: Integral a => a -> PadsPrinter (Bits64, md)
bits64_printFL _ (x, xmd) = fshow x

-- | Generator of random values for a PADS Bits64
bits64_genM :: Integral a => a -> PadsGen st Bits64
bits64_genM x = randNumBound (2^x - 1)

-- | A PADS Bits64 as literal data
bits64_serialize :: Int -> Bits64 -> CList
bits64_serialize b v = toCL [BinaryChunk (fromIntegral v) b]

-----------------------------------------------------------------

--type Int
type Int_md = Base_md

-- | Monadic parser for a PADS Int
int_parseM :: PadsParser (Int,Base_md)
int_parseM =
  handleEOF def "Int" $
  handleEOR def "Int" $ do
    c <- peekHeadP
    let isNeg = (c == '-')
    when isNeg (takeHeadP >> return ())
    digits <- satisfy Char.isDigit
    if not (null digits)
      then returnClean (digitListToInt isNeg digits)
      else returnError def (E.FoundWhenExpecting (mkStr c) "Int")

-- | Default value inserted by the parser for a PADS Int
int_def :: Int
int_def = 0

type instance PadsArg Int = ()
type instance Meta Int = Base_md
instance Pads1 () Int Base_md where
  parsePP1 () = int_parseM
  printFL1 () = int_printFL
  def1 () = int_def

-- | Printer for a PADS Int
int_printFL :: PadsPrinter (Int, Base_md)
int_printFL (i, bmd) = fshow i

-- | Generator of random values for a PADS Int
int_genM :: PadsGen st Int
int_genM = randNum

-- | A PADS Int as literal data
int_serialize :: Int -> CList
int_serialize i = toCL $ map CharChunk $ show i

-----------------------------------------------------------------

--type Integer
type Integer_md = Base_md

-- | Monadic parser for a PADS Integer
integer_parseM :: PadsParser (Integer,Base_md)
integer_parseM =
  handleEOF def "Integer" $
  handleEOR def "Integer" $ do
    c <- peekHeadP
    let isNeg = (c == '-')
    when isNeg (takeHeadP >> return ())
    digits <- satisfy Char.isDigit
    if not (null digits)
      then returnClean (toEnum $ digitListToInt isNeg digits)
      else returnError def (E.FoundWhenExpecting (mkStr c) "Integer")

-- | Default value inserted by the parser for a PADS Integer
integer_def :: Integer
integer_def = 0

type instance PadsArg Integer = ()
type instance Meta Integer = Base_md
instance Pads1 () Integer Base_md where
  parsePP1 () = integer_parseM
  printFL1 () = integer_printFL
  def1 () = integer_def

-- | Printer for a PADS Integer
integer_printFL :: PadsPrinter (Integer, Base_md)
integer_printFL (i, bmd) = fshow i

-- | Generator of random values for a PADS Integer
integer_genM :: PadsGen st Integer
integer_genM = randInteger

-- | A PADS Integer as literal data
integer_serialize :: Integer -> CList
integer_serialize i = toCL $ map CharChunk $ show i

-----------------------------------------------------------------

--type Float
type Float_md = Base_md

-- | Monadic parser for a PADS Float, e.g. "-3.1415"
float_parseM :: PadsParser (Float,Base_md)
float_parseM =
  handleEOF def "Float" $
  handleEOR def "Float" $ do
    -- Get leading sign
    c <- peekHeadP
    let isNeg = (c == '-')
    when isNeg (takeHeadP >> return ())
    let sign = if isNeg then "-" else ""
    -- Get digits before any dot
    digits1 <- satisfy Char.isDigit
    -- Get optional dot
    d <- peekHeadP
    let hasDot = (d == '.')
    when hasDot (takeHeadP >> return ())
    let dec = if hasDot then "." else ""
    -- Get digits after dot
    digits2 <- satisfy Char.isDigit
    -- Get optional exponent marker
    e <- peekHeadP
    let hasExp = (e == 'e')
    when hasExp (takeHeadP >> return ())
    let exp = if hasExp then "e" else ""
    -- Get optional exponent sign
    es <- peekHeadP
    let hasESign = (es == '-')
    when hasESign (takeHeadP >> return ())
    let expSign = if hasESign then "-" else ""
    -- Get digits in the exponent
    digits3 <- satisfy Char.isDigit
    -- As long as the double had digits
    if not (null digits1)
      then returnClean (read (sign ++digits1++dec++digits2++exp++expSign++digits3))
      else returnError def (E.FoundWhenExpecting (mkStr c) "Float")

-- | Default value inserted by the parser for a PADS Float
float_def :: Float
float_def = 0

type instance PadsArg Float = ()
type instance Meta Float = Base_md
instance Pads1 () Float Base_md where
  parsePP1 () = float_parseM
  printFL1 () = float_printFL
  def1 () = float_def

-- | Printer for a PADS Float
float_printFL :: PadsPrinter (Float, Base_md)
float_printFL (d, bmd) = fshow d

-- | Generator of random values for a PADS Float
float_genM :: PadsGen st Float
float_genM = randNum

-- | A PADS Float as literal data
float_serialize :: Float -> CList
float_serialize f = toCL $ map CharChunk $ show f

-----------------------------------------------------------------

--type Double
type Double_md = Base_md

-- | Monadic parser for a textual PADS Double, e.g. "-3.1415"
double_parseM :: PadsParser (Double,Base_md)
double_parseM =
  handleEOF def "Double" $
  handleEOR def "Double" $ do
    -- Get leading sign
    c <- peekHeadP
    let isNeg = (c == '-')
    when isNeg (takeHeadP >> return ())
    let sign = if isNeg then "-" else ""
    -- Get digits before any dot
    digits1 <- satisfy Char.isDigit
    -- Get optional dot
    d <- peekHeadP
    let hasDot = (d == '.')
    when hasDot (takeHeadP >> return ())
    let dec = if hasDot then "." else ""
    -- Get digits after dot
    digits2 <- satisfy Char.isDigit
    -- Get optional exponent marker
    e <- peekHeadP
    let hasExp = (e == 'e')
    when hasExp (takeHeadP >> return ())
    let exp = if hasExp then "e" else ""
    -- Get optional exponent sign
    es <- peekHeadP
    let hasESign = (es == '-')
    when hasESign (takeHeadP >> return ())
    let expSign = if hasESign then "-" else ""
    -- Get digits in the exponent
    digits3 <- satisfy Char.isDigit
    -- As long as the double had digits
    if not (null digits1)
      then returnClean (read (sign ++digits1++dec++digits2++exp++expSign++digits3))
      else returnError def (E.FoundWhenExpecting (mkStr c) "Double")

-- | Default value inserted by the parser for a PADS Float
double_def :: Double
double_def = 0

type instance PadsArg Double = ()
type instance Meta Double = Base_md
instance Pads1 () Double Base_md where
  parsePP1 () = double_parseM
  printFL1 () = double_printFL
  def1 () = 0

-- | Printer for a PADS Double
double_printFL :: PadsPrinter (Double, Base_md)
double_printFL (d, bmd) = fshow d

-- | Generator of random values for a PADS Double
double_genM :: PadsGen st Double
double_genM = randNum

-- | A PADS Double as literal data
double_serialize :: Double -> CList
double_serialize d = toCL $ map CharChunk $ show d

-----------------------------------------------------------------

-- | Parse an @a@ without using up the input.
type Try a = a
-- | Metadata type for a PADS Try
type Try_md a_md = (Base_md, a_md)

-- | Monadic parser for a PADS Try, given the parser for the type inside
try_parseM :: PadsMD md => PadsParser (rep,md) -> PadsParser (Try rep, Try_md md)
try_parseM p = do
  (rep,md) <- parseTry p
  return (rep, (cleanBasePD, md))

-- | Printer for a PADS Try. It prints nothing, since the input was not used
-- up.
try_printFL :: PadsPrinter (a,a_md) -> PadsPrinter (Try a,Try_md a_md)
try_printFL p _ = printNothing

-- | Default value inserted by the parser for a PADS Try
try_def :: a -> Try a
try_def d = d

-- | Generator of random values for a PADS Try
try_genM :: PadsGen st a -> PadsGen st (Try a)
try_genM g = g >>= return

--try_serialize :: Try a -> CList
try_serialize = id


-----------------------------------------------------------------

-- | One decimal digit.
type Digit = Int
-- | Metadata type for a PADS Digit
type Digit_md = Base_md

-- | Monadic parser for a PADS Digit according to @'isDigit'@
digit_parseM :: PadsParser (Digit, Base_md)
digit_parseM  =
  handleEOF def "Pdigit" $
  handleEOR def "Pdigit" $ do
    c <- takeHeadP
    if isDigit c
      then returnClean (digitToInt c)
      else returnError def (E.FoundWhenExpecting [c] "Digit")

-- | Default value inserted by the parser for a PADS Digit
digit_def :: Digit
digit_def = 0

-- | Printer for a PADS Digit
digit_printFL :: PadsPrinter (Digit, Base_md)
digit_printFL (i, bmd) = fshow i

-- | Generator of random values for a PADS Digit
digit_genM :: PadsGen st Digit
digit_genM = randNumBound 9

-- | A PADS Digit as literal data
digit_serialize :: Digit -> CList
digit_serialize d = toCL $ map CharChunk $ show d


-----------------------------------------------------------------

--type String
type String_md = Base_md

-- | Monadic parser for a PADS String
string_parseM :: PadsParser (String, Base_md)
string_parseM = do
  document <- getAllBinP
  returnClean $ C.unpack document

-- | Default value inserted by the parser for a PADS String
string_def = ""

type instance PadsArg String = ()
type instance Meta String = Base_md
instance Pads1 () String Base_md where
  parsePP1 () = string_parseM
  printFL1 () = string_printFL
  def1 () = string_def

-- | Printer for a PADS String
string_printFL :: PadsPrinter (String, Base_md)
string_printFL (str, bmd) = addString str

-- | Generator of random values for a PADS String
string_genM :: PadsGen st String
string_genM = stringVW_genM 100

-- | A PADS String as literal data
string_serialize :: String -> CList
string_serialize s = toCL $ map CharChunk s

-----------------------------------------------------------------


-- | All the input that is left, as bytes.
newtype Text = Text S.RawStream
  deriving (Eq, Show, Data, Typeable, Ord)
-- | Metadata type for a PADS Text
type Text_md = Base_md

-- | Monadic parser for a PADS Text
text_parseM :: PadsParser (Text, Base_md)
text_parseM = do
  document <- getAllBinP
  returnClean (Text document)

instance Pretty Text where
  ppr (Text str) = text "ASCII"

-- | Default value inserted by the parser for a PADS Text
text_def :: Text
text_def = Text $ B.pack []

type instance PadsArg Text = ()
type instance Meta Text = Base_md
instance Pads1 () Text Base_md where
  parsePP1 () = text_parseM
  printFL1 () = text_printFL
  def1 () = text_def

-- | Printer for a PADS Text
text_printFL :: PadsPrinter (Text, Base_md)
text_printFL (Text str, bmd) = addBString str

-- | Generator of random values for a PADS Text
text_genM :: PadsGen st Text
text_genM = Text <$> B.pack <$> (map S.chrToWord8) <$> stringVW_genM 500

-- | A PADS Text as literal data
text_serialize :: Text -> CList
text_serialize (Text b) = toCL $ ((map (CharChunk . S.word8ToChr)) . B.unpack) b

-----------------------------------------------------------------

-- | All the input that is left, as bytes.
newtype Binary = Binary S.RawStream
  deriving (Eq, Show, Data, Typeable, Ord)
-- | Metadata type for a PADS Binary
type Binary_md = Base_md

-- | Monadic parser for a PADS Binary
binary_parseM :: PadsParser (Binary, Base_md)
binary_parseM = do
  document <- getAllBinP
  returnClean (Binary document)

instance Pretty Binary where
  ppr (Binary str) = text "Binary"

-- | Default value inserted by the parser for a PADS Binary
binary_def :: Binary
binary_def = Binary $ B.pack []

type instance PadsArg Binary = ()
type instance Meta Binary = Base_md
instance Pads1 () Binary Base_md where
  parsePP1 () = binary_parseM
  printFL1 () = binary_printFL
  def1 () = binary_def

-- | Printer for a PADS Binary
binary_printFL :: PadsPrinter (Binary, Base_md)
binary_printFL (Binary bstr, bmd) = addBString bstr


-----------------------------------------------------------------

-- | string with end character. Ex:
--
-- > StringC ','
type StringC = String
-- | Metadata type for a PADS StringC
type StringC_md = Base_md

-- | Monadic parser for a PADS StringC
stringC_parseM :: Char -> PadsParser (StringC, Base_md)
stringC_parseM c =
  handleEOF (stringC_def c) "StringC" $
  handleEOR (stringC_def c) "StringC" $ do
    str <- satisfy (\c'-> c /= c')
    returnClean str

-- | Default value inserted by the parser for a PADS StringC
stringC_def c = ""

-- | Printer for a PADS StringC
stringC_printFL :: Char -> PadsPrinter (StringC, Base_md)
stringC_printFL c (str, bmd) = addString str

-- | Generator of random values for a PADS StringC
stringC_genM :: Char -> PadsGen st StringC
stringC_genM c = do
  i <- randNumBound 500
  replicateM i (randLetterExcluding c)

-- | A PADS StringC as literal data, followed by the end character
stringC_serialize :: Char -> StringC -> CList
stringC_serialize c s = (string_serialize s) `cAppend` (toCL [CharChunk c])

-----------------------------------------------------------------


-- | string of fixed length
type StringFW = String
-- | Metadata type for a PADS StringFW
type StringFW_md = Base_md

-- | Monadic parser for a PADS StringFW
stringFW_parseM :: Int -> PadsParser (StringFW, Base_md)
stringFW_parseM 0 = returnClean ""
stringFW_parseM n =
  handleEOF (stringFW_def n) "StringFW" $
  handleEOR (stringFW_def n) "StringFW" $ do
    str <- takeP n
    if (length str) == n
      then returnClean str
      else returnError (stringFW_def n) (E.Insufficient (length str) n)

-- | Default value inserted by the parser for a PADS StringFW
stringFW_def :: Int -> StringFW
stringFW_def n = replicate n 'X'

-- | Printer for a PADS StringFW
stringFW_printFL :: Int -> PadsPrinter (StringFW, Base_md)
stringFW_printFL n (str, bmd)  = addString (take n str)

-- | Generator of random values for a PADS StringFW
stringFW_genM :: Int -> PadsGen st StringFW
stringFW_genM i = replicateM i randLetter

-- | A PADS StringFW as literal data
stringFW_serialize :: Int -> StringFW -> CList
stringFW_serialize _ = string_serialize


-----------------------------------------------------------------

-- | string of variable length
type StringVW = String
-- | Metadata type for a PADS StringVW
type StringVW_md = Base_md

-- | Monadic parser for a PADS StringVW
stringVW_parseM :: Int -> PadsParser (StringVW, Base_md)
stringVW_parseM 0 = returnClean ""
stringVW_parseM n =
  handleEOF (stringVW_def n) "StringVW" $
  handleEOR (stringVW_def n) "StringVW" $ do
    str <- takeP n
    returnClean str

-- | Default value inserted by the parser for a PADS StringVW
stringVW_def :: Int -> StringVW
stringVW_def n = replicate n 'X'

-- | Printer for a PADS StringVW
stringVW_printFL :: Int -> PadsPrinter (StringVW, Base_md)
stringVW_printFL n (str, bmd)  = addString (take n str)

-- | Generator of random values for a PADS StringVW
stringVW_genM :: Int -> PadsGen st StringVW
stringVW_genM x = do
  i <- randNumBound x
  replicateM i randLetter

-- | A PADS StringVW as literal data
stringVW_serialize :: Int -> StringVW -> CList
stringVW_serialize i s = string_serialize s

---- string of variable length (end if EOR)
--type StringVW = String
--type StringVW_md = Base_md
--
--stringVW_parseM :: (Bool,Int) -> PadsParser (StringVW, Base_md)
--stringVW_parseM (endIfEOR,0) = returnClean ""
--stringVW_parseM (endIfEOR,n) = do
--  let (doEOF, doEOR) = if endIfEOR then (checkEOF, checkEOR) else (handleEOF, handleEOR)
--  doEOF "" "StringVW" $ doEOR "" "StringVW" $ do
--    c1 <- takeHeadP
--    (rest, rest_md) <- stringVW_parseM (endIfEOR,pred n)
--    return (c1:rest, rest_md)
--
--stringVW_def (endIfEOR,n) = replicate n 'X'
--
--stringVW_printFL :: (Bool,Int) -> PadsPrinter (StringVW, Base_md)
--stringVW_printFL (endIfEOR,n) (str, bmd)  = addString (take n str)

-----------------------------------------------------------------

-----------------------------------------------------------------

-- | string with matching expression. For example:
--
-- > [pads| type StrME = StringME 'a+' |]
type StringME = String
-- | Metadata type for a PADS StringME
type StringME_md = Base_md

-- | Monadic parser for a PADS StringME
stringME_parseM :: RE -> PadsParser (StringME, Base_md)
stringME_parseM re =
  handleEOF (stringME_def re) "StringME" $ do
    match <- regexMatchP re
    case match of
      Just str -> returnClean str
      Nothing  -> returnError (stringME_def re) (E.RegexMatchFail (show re))

-- | Default value inserted by the parser for a PADS StringME
stringME_def (RE re) = "" -- should invert the re
stringME_def (REd re d) = d

-- | Printer for a PADS StringME
stringME_printFL :: RE -> PadsPrinter (StringME, Base_md)
stringME_printFL re (str, bmd) = addString str
           -- We're not likely to check that str matches re

-- | Not implemented: calling it is an error. The message shows how to give a
-- generator of your own.
stringME_genM :: RE -> PadsGen st StringME
stringME_genM _
  = error $ "stringME_genM unimplemented: consider using the workaround \"type "
         ++ "XYZ = obtain StringME (RE) from StringME (RE) using <| "
         ++ "(const id, id) |> generator (gen)\" in your description to "
         ++ "provide your own regex-specific generator."

-- | A PADS StringME as literal data
stringME_serialize :: RE -> StringME -> CList
stringME_serialize _ s = string_serialize s

-----------------------------------------------------------------

-- | string matching given native regex. PADS uses posix regex (from the
--   regex-posix package). For example:
--
-- > [pads| StringSE <| RE "b|c" |>|]
type StringSE = String
-- | Metadata type for a PADS StringSE
type StringSE_md = Base_md

-- | Monadic parser for a PADS StringSE
stringSE_parseM :: RE -> PadsParser (StringSE, Base_md)
stringSE_parseM re =
  checkEOF (stringSE_def re) "StringSE" $
  checkEOR (stringSE_def re) "StringSE" $ do
    match <- regexStopP re
    case match of
      Just str -> returnClean str
      Nothing  -> returnError (stringSE_def re) (E.RegexMatchFail (show re))

-- | Default value inserted by the parser for a PADS StringSE
stringSE_def (RE re) = "" -- should invert the re
stringSE_def (REd re d) = d

-- | Printer for a PADS StringSE
stringSE_printFL :: RE -> PadsPrinter (StringSE, Base_md)
stringSE_printFL re (str, bmd) = addString str

-- | Not implemented: calling it is an error. The message shows how to give a
-- generator of your own.
stringSE_genM :: RE -> PadsGen st StringSE
stringSE_genM r
  = error $ "stringSE_genM unimplemented: consider using the workaround \"type "
         ++ "XYZ = obtain StringSE (" ++ show r ++ ") from StringSE ("
         ++ show r ++ ") using <| (const id, id) |> generator (gen)\" in your "
         ++ "description to provide your own regex-specific generator."

-- | A PADS StringSE as literal data
stringSE_serialize :: RE -> StringSE -> CList
stringSE_serialize _ s = string_serialize s


-----------------------------------------------------------------

-- | string with a predicate. For example:
--
-- > [pads| type Digits = StringP Char.isDigit |]
type StringP = String
-- | Metadata type for a PADS StringP
type StringP_md = Base_md

-- | Monadic parser for a PADS StringP
stringP_parseM :: (Char -> Bool) -> PadsParser (StringP, Base_md)
stringP_parseM p =
  handleEOF (stringP_def p) "StringP" $
  handleEOR (stringP_def p) "StringP" $ do
    str <- satisfy p
    returnClean str

-- | Default value inserted by the parser for a PADS StringP
stringP_def _ = ""

-- | Printer for a PADS StringP
stringP_printFL :: (Char -> Bool) -> PadsPrinter (StringP, Base_md)
stringP_printFL p (str, bmd) = addString str

-- | Not implemented: calling it is an error. The message shows how to give a
-- generator of your own.
stringP_genM :: (Char -> Bool) -> PadsGen st StringP
stringP_genM _
  = error $ "stringP_genM unimplemented: consider using the workaround \"type "
         ++ "XYZ = obtain StringP (pred) from StringP (pred) using <| "
         ++ "(const id, id) |> generator (gen)\" in your description to "
         ++ "provide your own predicate-specific generator."


-- | A PADS StringP as literal data
stringP_serialize :: (Char -> Bool) -> StringP -> CList
stringP_serialize _ s = string_serialize s


-----------------------------------------------------------------

-- | string predicate with escape condition
type StringPESC = String
-- | Metadata type for a PADS StringPESC
type StringPESC_md = Base_md

-- | Monadic parser for a PADS StringPESC
stringPESC_parseM :: (Bool, (Char, [Char])) -> PadsParser(StringPESC, Base_md)
stringPESC_parseM arg@(endIfEOR, (escape, stops)) =
 let (doEOF, doEOR) = if endIfEOR then (checkEOF, checkEOR) else (handleEOF, handleEOR)
 in
  doEOF "" "StringPESC" $
  doEOR "" "StringPESC" $ do
    { c1 <- peekHeadP
    ; if c1 `elem` stops then
         returnClean ""
      else if c1 == escape then do
         { takeHeadP
         ; doEOF [c1] "StringPESC" $
           doEOR [c1] "StringPESC" $ do
            { c2 <- takeHeadP
            ; if (c2 == escape) || (c2 `elem` stops) then do
                   { (rest, rest_md) <- stringPESC_parseM arg
                   ;  return (c2:rest, rest_md)
                   }
              else do
                   { (rest, rest_md) <- stringPESC_parseM arg
                   ; return (c1:c2:rest, rest_md)
                   }
            }
         } else do
            { c1 <- takeHeadP
            ; (rest, rest_md) <- stringPESC_parseM arg
            ; return (c1:rest, rest_md)
            }
    }

-- | Default value inserted by the parser for a PADS StringPESC
stringPESC_def :: (Bool, (Char, [Char])) -> String
stringPESC_def arg@(endIfEOR, (escape, stops)) = ""

-- | Printer for a PADS StringPESC
stringPESC_printFL :: (Bool, (Char, [Char])) -> PadsPrinter (StringPESC, Base_md)
stringPESC_printFL (_, (escape, stops)) (str, bmd) =
  let replace c = if c `elem` stops then escape : [c] else [c]
      newStr =  concat (map replace str)
  in addString newStr

-- | Not implemented: calling it is an error.
stringPESC_genM :: (Bool, (Char, [Char])) -> PadsGen st StringPESC
stringPESC_genM _ = error "stringPESC_genM: unimplemented"

-- | A PADS StringPESC as literal data
stringPESC_serialize :: (Bool, (Char, [Char])) -> StringPESC -> CList
stringPESC_serialize _ s = string_serialize s

-----------------------------------------------------------------
-- Non-byte-aligned (NB) types


-- | A character that may start at any bit, not only at the first bit of a
-- byte.
type CharNB = Char
-- | Metadata type for a PADS CharNB
type CharNB_md = Base_md

-- | Monadic parser for a PADS CharNB
charNB_parseM :: PadsParser (CharNB, Base_md)
charNB_parseM =
    handleEOF def "CharNB" $
    handleEOR def "CharNB" $ do
        c <- takeBitsP 8
        returnClean (S.word8ToChr (fromIntegral c :: Word8))

-- | Default value inserted by the parser for a PADS CharNB
charNB_def :: Char
charNB_def = char_def

-- | Printer for a PADS CharNB
charNB_printFL :: PadsPrinter (CharNB, md)
charNB_printFL (c, bmd) = addString [c]

-- | Generator of random values for a PADS CharNB
charNB_genM :: PadsGen st CharNB
charNB_genM = char_genM

-- | A PADS CharNB as literal data
charNB_serialize :: CharNB -> CList
charNB_serialize = char_serialize

-----------------------------------------------------------------


-- | The rest of the record as a string that may start at any bit.
type StringNB = String
-- | Metadata type for a PADS StringNB
type StringNB_md = Base_md

-- | Monadic parser for a PADS StringNB
stringNB_parseM :: PadsParser (String, Base_md)
stringNB_parseM = do
    str <- drainSourceNBP
    returnClean str

-- | Default value inserted by the parser for a PADS StringNB
stringNB_def = string_def

-- | Printer for a PADS StringNB
stringNB_printFL :: PadsPrinter (String, Base_md)
stringNB_printFL = string_printFL

-- | Generator of random values for a PADS StringNB
stringNB_genM :: PadsGen st StringNB
stringNB_genM = string_genM

-----------------------------------------------------------------

-- | Like 'StringC', but it may start at any bit.
type StringCNB = String
-- | Metadata type for a PADS StringCNB
type StringCNB_md = Base_md

-- | Monadic parser for a PADS StringCNB
stringCNB_parseM :: Char -> PadsParser (StringCNB, Base_md)
stringCNB_parseM c =
    handleEOF (stringCNB_def c) "StringCNB" $
    handleEOR (stringCNB_def c) "StringCNB" $ do
        str <- satisfyNBP (\c' -> c /= c')
        returnClean str

-- | Default value inserted by the parser for a PADS StringCNB
stringCNB_def :: Char -> StringCNB
stringCNB_def = stringC_def

-- | Printer for a PADS StringCNB
stringCNB_printFL :: Char -> PadsPrinter (StringCNB, Base_md)
stringCNB_printFL = stringC_printFL

-- | Generator of random values for a PADS StringCNB
stringCNB_genM :: Char -> PadsGen st StringCNB
stringCNB_genM = stringC_genM

-- | A PADS StringCNB as literal data, followed by the end character
stringCNB_serialize :: Char -> StringC -> CList
stringCNB_serialize = stringC_serialize


-----------------------------------------------------------------

-- | Like 'StringFW', but it may start at any bit.
type StringFWNB = String
-- | Metadata type for a PADS StringFWNB
type StringFWNB_md = Base_md

-- | Monadic parser for a PADS StringFWNB
stringFWNB_parseM :: Int -> PadsParser (StringFW, Base_md)
stringFWNB_parseM 0 = returnClean ""
stringFWNB_parseM n =
    handleEOF (stringFWNB_def n) "StringFWNB" $
    handleEOR (stringFWNB_def n) "StringFWNB" $ do
        str <- takeBytesNBP n
        let str' = map S.word8ToChr (B.unpack str)
        if (length str') == n
            then returnClean str'
            else returnError (stringFWNB_def n) (E.Insufficient (length str') n)

-- | Default value inserted by the parser for a PADS StringFWNB
stringFWNB_def :: Int -> StringFW
stringFWNB_def n = replicate n 'X'

-- | Printer for a PADS StringFWNB
stringFWNB_printFL :: Int -> PadsPrinter (StringFW, Base_md)
stringFWNB_printFL = stringFW_printFL

-- | Generator of random values for a PADS StringFWNB
stringFWNB_genM :: Int -> PadsGen st StringFWNB
stringFWNB_genM = stringFW_genM

-- | A PADS StringFWNB as literal data
stringFWNB_serialize :: Int -> StringFWNB -> CList
stringFWNB_serialize _ = string_serialize

-----------------------------------------------------------------

-- | Like 'Bytes', but they may start at any bit.
type BytesNB = S.RawStream
-- | Metadata type for a PADS BytesNB
type BytesNB_md = Base_md

-- | Monadic parser for a PADS BytesNB
bytesNB_parseM :: Int -> PadsParser (BytesNB, BytesNB_md)
bytesNB_parseM n =
    handleEOF (def1 n) "BytesNB" $
    handleEOR (def1 n) "BytesNB" $ do
        bytes <- takeBytesNBP n
        if B.length bytes == n
            then returnClean bytes
            else returnError (def1 n) (E.Insufficient (B.length bytes) n)

-- | Printer for a PADS BytesNB
bytesNB_printFL :: Int -> PadsPrinter (BytesNB, BytesNB_md)
bytesNB_printFL = bytes_printFL

-- | Default value inserted by the parser for a PADS BytesNB
bytesNB_def :: Int -> BytesNB
bytesNB_def = bytes_def

-- | Generator of random values for a PADS BytesNB
bytesNB_genM :: Int -> PadsGen st BytesNB
bytesNB_genM = bytes_genM

-- | A PADS BytesNB as literal data
bytesNB_serialize :: Int -> BytesNB -> CList
bytesNB_serialize = bytes_serialize

-----------------------------------------------------------------


-- | Chunks represent an abstraction of literal data, and allow for easy
-- consumption and concatenation into one ByteString of data, which can be
-- written to disk. Each BinaryChunk represents the value val .&. (2^bits - 1)
data Chunk = CharChunk   Char
           | BinaryChunk { val :: Integer, bits :: Int }
    deriving (Eq, Show, Lift)

-- | fromChunks provides a translation from Chunks to a list of bytes. It
-- accomplishes this in time linear to the length of the list of Chunks. It
-- converts each chunk into "bits" (a list of 1's and 0's), then splits that
-- into "bytes" (lists of length 8 each) to simplify combination in non-byte-
-- aligned cases.
fromChunks :: [Chunk] -> B.ByteString
fromChunks cs = let
  bits = concat $ chunksToBits cs
  toPad = case (8 - ((length bits) `mod` 8)) of 8 -> 0; x -> x
  padding = replicate toPad 0
  bytes = asBytes $ bits ++ padding
  in if   (length (bits ++ padding) `mod` 8) /= 0
     then error "fromChunks: bug in binary conversion"
     else B.pack $ map fromBytes bytes
  where
    -- | Dispatches to toPaddedBits depending on Chunk type
    chunksToBits :: [Chunk] -> [[Word8]]
    chunksToBits [] = []
    chunksToBits ((CharChunk c):cs) =
      (toPaddedBits (fromEnum c) 8) : chunksToBits cs
    chunksToBits ((BinaryChunk v b):cs) =
      (toPaddedBits v            b) : chunksToBits cs

    -- | Ensure every value includes the number of bits it's meant to, since
    -- toBits won't include 0s when necessary
    toPaddedBits :: Integral a => a -> Int -> [Word8]
    toPaddedBits x padTo = let
      x' = toBits x []
      padding = replicate (padTo - length x') 0
      in if   (padTo - length x') < 0
         then drop (abs $ padTo - length x') x'
         else padding ++ x'

    -- | Straightforward decimal-to-bits conversion
    toBits :: Integral a => a -> [Word8] -> [Word8]
    toBits 0 [] = [0]
    toBits 0 bs = bs
    toBits x bs = toBits (x `div` 2) (fromIntegral x `mod` 2 : bs)

    -- | Split list of 1s and 0s into lists of length 8 each
    asBytes :: [Word8] -> [[Word8]]
    asBytes [] = []
    asBytes xs = (take 8 xs) : (asBytes $ drop 8 xs)

    -- | Convert a list of 8 bits into a decimal byte
    fromBytes :: [Word8] -> Word8
    fromBytes bs = let
      withPowers = zip bs (reverse [0..7])
      in foldr1 (+) (map (\(b,p) -> b * 2^p) withPowers)

-- | Chunks, held as a function that puts them in front of other chunks, so
-- that joining two of them takes constant time.
type CList = [Chunk] -> [Chunk]

-- For debugging mostly
instance Show CList where
  show cl = show $ fromCL cl

-- | Join two groups of chunks.
cAppend :: CList -> CList -> CList
cs1 `cAppend` cs2 = cs1 . cs2

-- | Join a list of groups of chunks.
cConcat :: [CList] -> CList
cConcat cl = foldr cAppend id cl

-- | From a list of chunks.
toCL :: [Chunk] -> CList
toCL cs = (cs ++)

-- | To a list of chunks.
fromCL :: CList -> [Chunk]
fromCL cl = cl []

-- | Values that can stand as a literal in a description, for use by
-- serializers.
class ExpSerialize a where
  -- | The value as literal data.
  exp_serialize :: a -> CList

instance ExpSerialize Char where
  exp_serialize = char_serialize

instance ExpSerialize [Char] where
  exp_serialize = string_serialize

instance ExpSerialize RE where
  exp_serialize _ = string_serialize "RegEx Literal"

-- This instance doesn't overlap with the above three, though GHC's constraint-
-- matching logic obscures that fact. Since a. no other instance is "strictly
-- more specific" and b. this instance is the only incoherent one, the
-- INCOHERENT pragma can be applied safely here without fear of undefined
-- behavior (likely failure) by GHC choosing a random/incorrect instance. See
-- the GHC user's guide at section 10.8.3.6 for more details.
instance {-# INCOHERENT #-} (Num a, Show a) => ExpSerialize a where
  exp_serialize x = toCL $ map CharChunk $ show x

-----------------------------------------------------------------

-- | Values that can stand as a literal in a description: characters, strings
-- and regular expressions.
class LitParse a where
  -- | Parse exactly this literal.
  litParse :: a -> PadsParser ((), Base_md)
  -- | Print this literal.
  litPrint :: a -> FList

-- | Parse the given string. If it comes later in the record, everything up to
-- its end is taken and reported as an error.
strLit_parseM :: String -> PadsParser ((), Base_md)
strLit_parseM s =
  handleEOF () s $
  handleEOR () s $ do
    match <- scanStrP s
    case match of
      Just []   -> returnClean ()
      Just junk -> returnError () (E.ExtraBeforeLiteral s)
      Nothing   -> returnError () (E.MissingLiteral     s)

-- | Print the given string.
strLit_printFL :: String -> FList
strLit_printFL str = addString str

instance LitParse Char where
  litParse = charLit_parseM
  litPrint = charLit_printFL

-- | Parse the given character. If it comes later in the record, everything up
-- to it is taken and reported as an error.
charLit_parseM :: Char -> PadsParser ((),Base_md)
charLit_parseM c =
  handleEOF () (mkStr c) $
  handleEOR () (mkStr c) $ do
    c' <- takeHeadP
    if c == c' then returnClean () else do
      foundIt <- scanP c
      returnError () (if foundIt
                      then E.ExtraBeforeLiteral (mkStr c)
                      else E.MissingLiteral     (mkStr c))

-- | Print the given character.
charLit_printFL :: Char -> FList
charLit_printFL c = addString [c]

instance LitParse String where
  litParse = strLit_parseM
  litPrint = strLit_printFL


instance LitParse RE where
  litParse = reLit_parseM
  litPrint = reLit_printFL

-- | Parse text that matches the given expression, and keep only its metadata.
reLit_parseM :: RE -> PadsParser ((), Base_md)
reLit_parseM re = do
  (match, md) <- stringME_parseM re
  if numErrors md == 0
    then return ((), md)
    else badReturn ((), md)

-- | Print the default text of the expression, or a fixed marker if it has
-- none.
reLit_printFL :: RE -> FList
reLit_printFL (RE re) = addString "--REGEXP LITERAL-- "
reLit_printFL (REd re def) = addString def

-- | End of File
type EOF = ()
-- | Metadata type for a PADS EOF
type EOF_md = Base_md

-- | Monadic parser for a PADS EOF
eof_parseM :: PadsParser (EOF, Base_md)
eof_parseM = do
  isEof <- isEOFP
  if isEof then returnClean ()
           else returnError () (E.ExtraBeforeLiteral "Eof")

-- | End of Record
type EOR = ()
-- | Metadata type for a PADS EOR
type EOR_md = Base_md

-- | Monadic parser for a PADS EOR
eor_parseM :: PadsParser (EOR, Base_md)
eor_parseM =
   handleEOF () "EOR" $ do
   isEor <- isEORP
   if isEor then doLineEnd
     else returnError () (E.LineError "Expecting EOR")

-- | Printer for a PADS EOR
eor_printFL :: (EOR,Base_md) -> FList
eor_printFL = const eorLit_printFL

-- | Printer for a PADS EOR
eOR_printFL = eor_printFL

-- | Default value inserted by the parser for a PADS EOR
eOR_def :: EOR
eOR_def = ()

-- | Printer for a PADS EOF
eof_printFL :: (EOF,Base_md) -> FList
eof_printFL = const eofLit_printFL

-- | Generator of random values for a PADS EOR
eOR_genM :: PadsGen st EOR
eOR_genM = return eOR_def

-- | A PADS EOR as literal data
eOR_serialize :: CList
eOR_serialize = toCL [CharChunk '\n']

-- | Printer for a PADS EOF
eOF_printFL = eof_printFL

-- | Default value inserted by the parser for a PADS EOF
eOF_def :: EOF
eOF_def = ()

-- | Generator of random values for a PADS EOF
eOF_genM :: PadsGen st EOF
eOF_genM = return eOF_def

-- | A PADS EOF as literal data
eOF_serialize :: CList
eOF_serialize = toCL []

-- | Print the end of a record.
eorLit_printFL :: FList
eorLit_printFL = printEOR

-- | Print the end of the file, which is nothing.
eofLit_printFL ::  FList
eofLit_printFL = printEOF

-----------------------------------------------------------------

-- | Nothing: uses up no input and always succeeds.
newtype Void = Void ()
  deriving (Eq, Show, Data, Typeable, Ord)
-- | Metadata type for a PADS Void
type Void_md = Base_md

-- | Monadic parser for a PADS Void
void_parseM :: PadsParser (Void, Base_md)
void_parseM = returnClean (Void ())

-- | Default value inserted by the parser for a PADS Void
void_def :: Void
void_def = Void ()

type instance Meta Void = Base_md
instance Pads1 () Void Base_md where
  parsePP1 () = void_parseM
  printFL1 () = void_printFL
  def1 () = void_def

-- | Printer for a PADS Void
void_printFL :: PadsPrinter (Void,Base_md)
void_printFL v = nil

-- | Generator of random values for a PADS Void
void_genM :: PadsGen st Void
void_genM = return void_def

-- | A PADS Void as literal data
void_serialize :: CList
void_serialize = toCL []



-- | Print a string.
pstrLit_printQ :: String -> FList
pstrLit_printQ str = addString str

-- | Print three strings after each other.
tuple_printQ :: (String, String, String) -> FList
tuple_printQ (s1,s2,s3) = pstrLit_printQ s1 +++ pstrLit_printQ s2 +++ pstrLit_printQ s3

-- | Print three strings and a newline.
rtuple_printQ :: (String, String, String) -> FList
rtuple_printQ ss = tuple_printQ ss +++ (addString ['\n'])

-- | Print a list of string triples, one on each line.
list_printQ :: [(String,String,String)] -> FList
list_printQ [] =  nil
list_printQ (item:items) = rtuple_printQ item +++ list_printQ items








----------------------------------

-- | @handleEOF v s p@ runs @p@, but at the end of the file it returns @v@ with
-- the error that @s@ was expected.
handleEOF val str p
  = do { isEof <- isEOFP
       ; if isEof then
           returnError val (E.FoundWhenExpecting "EOF" str)
         else p}

-- | Like 'handleEOF', for the end of the record.
handleEOR val str p
  = do { isEor <- isEORP
       ; if isEor then
           returnError val (E.FoundWhenExpecting "EOR" str)
         else p}

-- | @checkEOF v s p@ runs @p@, but at the end of the file it returns @v@
-- without an error.
checkEOF val str p
  = do { isEof <- isEOFP
       ; if isEof then
           returnClean val
         else p}

-- | Like 'checkEOF', for the end of the record.
checkEOR val str p
  = do { isEor <- isEORP
       ; if isEor then
           returnClean val
         else p}

----------------------------------
-- BINARY TYPES --
----------------------------------


-- | The given number of bytes.
type Bytes    = S.RawStream
-- | Metadata type for a PADS Bytes
type Bytes_md = Base_md

-- | Monadic parser for a PADS Bytes
bytes_parseM :: Int -> PadsParser (Bytes,Bytes_md)
bytes_parseM n =
  handleEOF (def1 n) "Bytes" $
  handleEOR (def1 n) "Bytes" $ do
    bytes <- takeBytesP n
    if B.length bytes == n
      then returnClean bytes
      else returnError (def1 n) (E.Insufficient (B.length bytes) n)

-- | Printer for a PADS Bytes
bytes_printFL :: Int -> PadsPrinter (Bytes, Bytes_md)
bytes_printFL n (bs, bmd) =
  addBString bs

-- | Default value inserted by the parser for a PADS Bytes
bytes_def :: Int -> Bytes
bytes_def i = B.pack $ replicate i (0::Word8)

-- | Generator of random values for a PADS Bytes
bytes_genM :: Int -> PadsGen st Bytes
bytes_genM i = do
  w8s <- replicateM i $ randNumBound (255 :: Word8)
  return $ B.pack w8s

-- | A PADS Bytes as literal data
bytes_serialize :: Int -> Bytes -> CList
bytes_serialize _ bs = toCL $ map (CharChunk . S.word8ToChr) $ B.unpack bs

type instance PadsArg Bytes = Int
type instance Meta Bytes = Bytes_md
instance Pads1 Int Bytes Bytes_md where
  parsePP1 = bytes_parseM
  printFL1 = bytes_printFL
  def1 i = bytes_def i


{- Helper functions -}
-- | The character in single quotes, for error messages.
mkStr c = "'" ++ [c] ++ "'"

-- | Some PADS types, PConstrain for instance, are designed to have access to
-- parsed metadata, stored as the variable md. In parsing, metadata is created
-- and supplied to the constraint at the correct time in the generated parsing
-- functions.
-- However, during generation of generation functions, no metadata exists.
-- Providing this variable assignment prevents compile time errors of functions
-- with predicates that refer to md, and is safe wrt parsing predicates
-- because the md variables in their generated code are bound in lambdas.
md = Base_md 0 Nothing
