{-# LANGUAGE FlexibleContexts, DeriveDataTypeable #-}
{-# OPTIONS_HADDOCK prune #-}
{-|
  Module      : Language.Pads.PadsPrinter
  Description : Lazy Pads printing monad
  Copyright   : (c) 2011
                Kathleen Fisher <kathleen.fisher@gmail.com>
                John Launchbury <john.launchbury@gmail.com>
  License     : MIT
  Maintainer  : Karl Cronburg <karl@cs.tufts.edu>
  Stability   : experimental

	This module provides a way to lazily append to a ByteString for the purpose
	of printing said ByteString.

-}
module Language.Pads.PadsPrinter where

import qualified Data.ByteString as B
import qualified Language.Pads.Source as S
import qualified Data.List as List
import Language.Pads.Errors
import Data.Typeable
import Language.Pads.MetaData
import Data.Data

{- Printing Monad -}

-- | A printer: turns a value, usually a pair of a representation and its
-- metadata, into output.
type PadsPrinter a = a -> FList

-- Lazy append-lists

-- | Output, held as a function that puts bytes in front of other bytes, so
-- that joining two outputs takes constant time.
type FList = B.ByteString -> B.ByteString

-- | Join two outputs.
(+++) :: FList -> FList -> FList
p +++ q = p . q

-- | No output.
nil :: FList
nil = id

-- | Join a list of outputs.
concatFL :: [FList] -> FList
concatFL fs = foldr (+++) nil fs

-- | No output. The same as 'nil'.
printNothing :: FList
printNothing ws = ws

-- | Output the given bytes.
addBString :: B.ByteString -> FList
addBString bs = B.append bs

-- | Output the given string.
addString :: String -> FList
addString s = B.append (S.strToByteString s)

-- | Output a value as 'show' gives it.
fshow :: Show a => a -> FList
fshow x = B.append (S.strToByteString (show x))

-- | Output the end of a record, a newline.
printEOR :: FList
printEOR = addString ['\n']

-- | Output for the end of the file, which is nothing.
printEOF :: FList
printEOF = addString []

-- | Output followed by the end of a record.
endRecord :: FList -> FList
endRecord fst = fst +++ printEOR

-- | Write the output to the terminal, as a list of byte values. For debugging.
printF :: FList -> IO ()
printF q = Prelude.print (B.unpack (q B.empty))

--------------------------------------------------

-- | The same as 'printList', without a type signature.
printList' (reps, (_,mds)) printItem printSep printTerm = (concatFL (List.intersperse printSep (map printItem (zip reps $ mds ++ repeat myempty))) ) +++ printTerm

-- | Print a list, given the printer of one element, the separator and the
-- terminator. Elements without metadata get empty metadata.
printList :: (Data r,Data m) => (PadsPrinter (r,m)) -> FList -> FList -> ([r], (Base_md,[m])) -> FList
printList printItem printSep printTerm (reps, (_,mds)) =
   (concatFL (List.intersperse printSep (map printItem (zip reps $ mds ++ repeat myempty))) )
   +++ printTerm

{-



type IntPair = (Int,"|",Int)

=====>

type IntPair    = (Int, Int)
type IntPair_md = (Base_md, (Base_md, Base_md))

intPair_parseM
       = let
           f_rep x1 x3 = (x1, x3)
           f_md x1 x2 x3
             = (mergeBaseMDs
                  [get_md_header x1, get_md_header x2, get_md_header x3],
                (x1, x3))
         in
           (((return (f_rep, f_md) =@= int_parseM) =@ strLit_parseM "|")
          =@=
            int_parseM)

intPair_parseS = parseStringInput intPair_parseM]

intPair_printFL (r,m)
  = case (r,m) of
      ((r1,r2),(_,(m1,m2)))
        -> int_PrintFL (r1,m1) +++
           addString "|" +++
           int_PrintFL (r2,m2)

-}
