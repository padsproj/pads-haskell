{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_GHC -Wall #-}
{-# OPTIONS_HADDOCK prune #-}
{-|
  Module      : Language.Pads.TH
  Description : Template Haskell utilities
  Copyright   : (c) 2011
                Kathleen Fisher <kathleen.fisher@gmail.com>
                John Launchbury <john.launchbury@gmail.com>
  License     : MIT
  Maintainer  : Karl Cronburg <karl@cs.tufts.edu>
  Stability   : experimental

-}
module Language.Pads.TH where

import Language.Haskell.TH as TH
import Language.Haskell.TH.Syntax
import Control.Monad
import Data.Char

-- | A pattern with the type it has. See 'patToTy'.
typeAnnotate :: Maybe TH.Pat -> Maybe (TH.Pat, TH.Type)
typeAnnotate Nothing = Nothing
typeAnnotate (Just pat) = Just (pat, patToTy pat)

-- | Pair up two values. An error if only one of them is there.
mergeMaybe :: Maybe a -> Maybe b -> Maybe (a,b)
mergeMaybe m1 m2 = case (m1,m2) of
  (Nothing, Nothing) -> Nothing
  (Just d1, Just d2) -> Just (d1,d2)
  _ -> error "mergeMaybe given two maybes in different states."

-- | Change the first character of a string.
mapFstChar :: (Char -> Char) -> String -> String
mapFstChar _ [] = []
mapFstChar f (c:cs) = f c : cs

-- | Make the first character upper case, or lower case. The rest of the string
-- stays as it is.
strToUpper, strToLower :: String -> String
strToUpper = mapFstChar toUpper
strToLower = mapFstChar toLower

-- | Apply the first expression to the others.
applyE :: [Exp] -> Exp
applyE ts = foldl1 AppE ts

-- | Apply the first type to the others.
applyT :: [Type] -> Type
applyT ts = foldl1 AppT ts

-- | @abstractT t [a, b]@ is the type @a -> b -> t@.
abstractT :: Type -> [Type] -> Type
abstractT t ts = foldr arrow t ts
  where
    t1 `arrow` t2 = (ArrowT `AppT` t1) `AppT` t2

-- | The type of a function from the first type to the second.
arrowTy :: Type -> Type -> Type
arrowTy ty1 ty2 = (ArrowT `AppT` ty1) `AppT` ty2


-- | A list type or a tuple type. A tuple of one type is that type itself.
mkListT, mkTupleT :: [Type] -> Type
mkListT ts = foldl AppT ListT ts
mkTupleT [t] = t
mkTupleT ts  = foldl AppT (TupleT (length ts)) ts

-- | Tuple expressions and patterns. A list of one gives the element itself:
-- since GHC 8.10 a 'TupE' or 'TupP' of one element means the type @Solo@.
mkTupE :: [Exp] -> Exp
mkTupE [e] = e
mkTupE es  = TupE (map Just es)

-- | A tuple pattern. See 'mkTupE'.
mkTupP :: [Pat] -> Pat
mkTupP [p] = p
mkTupP ps  = TupP ps

-- | A type variable of a type, data or newtype declaration.
declTV :: Name -> TyVarBndr BndrVis
declTV n = PlainTV n BndrReq

-- | A type variable bound by a @forall@.
forallTV :: Name -> TyVarBndr Specificity
forallTV n = PlainTV n SpecifiedSpec

-- | A list, or a tuple, of variables.
listTH, tupleTH :: [Name] -> Q Exp
listTH xs = return (ListE (map VarE xs))
tupleTH xs = return (mkTupE (map VarE xs))



-- | The size of a tuple type and the types in it.
tupleTyToListofTys :: Type -> (Int,[Type])

-- for tuples encoded as AppT (,) (AppT a b)
tupleTyToListofTys (AppT (TupleT n) ty0) = (n, collect ty0)
  where
  collect ty = case ty of
    AppT ty' tys' -> ty' : collect tys'
    _             -> [ty]

-- for tuples encoded as AppT (AppT (,) a) b
tupleTyToListofTys ty0 = collect ty0 []
  where
  collect ty acc = case ty of
    TupleT n     -> (n, acc)
    AppT tys ty' -> collect tys (ty':acc)
    _            -> error "typeleTyToListofTys: unexpected type"

-- | A name as an expression and as a pattern.
genPE :: Name -> (Exp,Pat)
genPE name = (VarE name, VarP name)

-- | Like 'genPE', in the 'Q' monad.
genPEQ :: Name -> (Q Exp, Q Pat)
genPEQ name = (return (VarE name), return (VarP name))

-- | A new name, as an expression and as a pattern.
doGenPE :: String -> Q (Exp,Pat)
doGenPE str = do {
  ; name <- newName str
  ; return (VarE name, VarP name)
  }

-- | Several new names, as expressions and as patterns.
doGenPEs :: Int -> String -> Q([TH.Exp], [TH.Pat])
doGenPEs n str = do
  { varpats <- replicateM n (doGenPE str)
  ; return (unzip varpats)
  }

{- XXX: need to add location information so can report location of error messages. -}
-- | The type of a pattern. An error if the pattern does not show it, as with a
-- variable without a type annotation.
patToTy :: TH.Pat -> TH.Type
patToTy pat = case pat of
  LitP l      -> litToTy l
  VarP n      -> error ("Variable "++ (showName n) ++ " needs a type annotation.")
  TupP pats   -> mkTupleT (map patToTy pats)
  InfixP _ n _ -> error ("Infix constructor "++ (showName n) ++ " application needs a type annotation.")
  TildeP p    -> patToTy p
  BangP  p    -> patToTy p
  AsP _ p     -> patToTy p
  WildP       -> error "Wild card patterns are not supported in PADS declarations."
  {- I think this is the correct represtentation of a line type. -}
  RecP name _fieldPats -> ConT name
  ListP pats  -> mkListT (map patToTy pats)
  SigP _ ty   -> ty
  ParensP pat' -> patToTy pat'
  _           -> error ("patToTy: unexpected pat: " ++ show pat)

-- | The type of a literal.
litToTy :: TH.Lit -> TH.Type
litToTy lit = ConT $ case lit of
  CharL _       -> ''Char
  StringL _     -> ''String
  IntegerL _    -> ''Integer
  RationalL _   -> ''Rational
  IntPrimL  _   -> ''Integer
  WordPrimL _   -> ''Integer
  FloatPrimL _  -> ''Rational
  DoublePrimL _ -> ''Rational
  _             -> error ("litToTy: unexpected lit: " ++ show lit)

-- | The expression that builds what a pattern matches. An error for a wild
-- card.
patToExp :: TH.Pat -> TH.Exp
patToExp pat = case pat of
  LitP l      -> LitE l
  VarP n      -> VarE n
  TupP pats   -> mkTupE (map patToExp pats)
  InfixP p1 n p2 -> InfixE (Just (patToExp p1)) (VarE n) (Just (patToExp p2))
  TildeP p    -> patToExp p
  BangP  p    -> patToExp p
  AsP n _     -> VarE n
  WildP       -> error "Wild card patterns are not supported in PADS declarations. Can't convert to expression"

  {-  I think this is the correct represtentation of a line type. -}
  RecP name fieldPats -> RecConE name (map fieldPatToExp fieldPats)
  ListP pats  -> ListE (map patToExp pats)
  SigP p _ty  -> patToExp p
  ParensP p   -> patToExp p
  _           -> error ("patToExp: unexpected pat: " ++ show pat)

-- | 'patToExp' for one field of a record.
fieldPatToExp :: (a,Pat) -> (a,Exp)
fieldPatToExp (n,p) = (n, patToExp p)

-- | A 'Bool' as an expression.
boolToExpE :: Bool -> Exp
boolToExpE True = ConE 'True
boolToExpE False = ConE 'False

-- generate globally scoped unique variables as suggested in https://ghc.haskell.org/trac/ghc/ticket/5398
mangleName :: Name -> Name
mangleName name@(Name occ fl) = case fl of
  NameU u -> Name (mkOccName (occString occ ++ "_" ++ show u)) fl
  _       -> name
