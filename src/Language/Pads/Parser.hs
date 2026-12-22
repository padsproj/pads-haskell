{-# OPTIONS_HADDOCK prune #-}
{-|
  Module      : Language.Pads.Parser
  Description : Parser for the syntax of Pads
  Copyright   : (c) 2011
                Kathleen Fisher <kathleen.fisher@gmail.com>
                John Launchbury <john.launchbury@gmail.com>
  License     : MIT
  Maintainer  : Karl Cronburg <karl@cs.tufts.edu>
  Stability   : experimental

  This module implements the parser for the PADS syntax in Haskell using parser
  combinators.
-}
module Language.Pads.Parser where

import Language.Pads.Syntax


import Text.Parsec hiding (upper,lower)
import qualified Text.Parsec.String as PS
import Text.Parsec.Error
import Text.Parsec.Prim as PP
import qualified Text.Parsec.Token as PT
import Text.Parsec.Language
import Text.ParserCombinators.Parsec.Language
import Text.ParserCombinators.Parsec.Pos
import Text.Parsec.Expr
import Control.Monad

import qualified Language.Haskell.Meta as LHM
import Language.Haskell.TH

import Data.Char
--import System.FilePath.Glob



-- | A parser for the text of a quasi-quotation.
type Parser = PS.Parser
-- | The type variables in scope.
type Env    = [String]

-- | The main entry point for the Pads QuasiQuoter
parsePadsDecls :: SourceName -> Line -> Column -> String -> Either ParseError [PadsDecl]
parsePadsDecls fileName line column input
  = PP.parse (do { setPosition (newPos fileName line column)
                 ; whiteSpace
                 ; x <- padsDecls
                 ; whiteSpace
                 ; eof <|> errorParse
                 ; return x
                 }) fileName input

-- | Used when the declarations do not parse.
errorParse = do
  { rest <- manyTill anyToken eof
  ; unexpected rest }

-------------------------------------------------------------------------------
-- * PADS DECLARATIONS

-- | Any number of declarations.
padsDecls :: Parser [PadsDecl]
padsDecls = option [] (many1 topDecl)

-- | One declaration of any kind.
topDecl :: Parser PadsDecl
topDecl
  =  typeDecl <|> dataDecl <|> newDecl <|> obtainDecl
 <?> "Pads declaration keyword"

-- | @type T a (x :: Int) = ...@
typeDecl :: Parser PadsDecl
typeDecl
  = do { reserved "type"
       ; (id,env) <- declLHS; pat <- patLHS
       ; rhs <- ptype env
       ; genM <- optionMaybe gen
       ; return (PadsDeclType id env pat rhs genM)
       } <?> "Pads type declaration"

-- | @data T a = ... deriving ...@
dataDecl :: Parser PadsDecl
dataDecl
  = do { reserved "data"
       ; (id,env) <- declLHS; pat <- patLHS
       ; rhs <- dataRHS env; drvs <- option [] derives
       ; return (PadsDeclData id env pat rhs drvs)
       } <?> "Pads data declaration"

-- | @newtype T a = ... deriving ...@
newDecl :: Parser PadsDecl
newDecl
  = do { reserved "newtype"
       ; (id,env) <- declLHS; pat <- patLHS
       ; rhs <- newRHS env; drvs <- option [] derives
       ; return (PadsDeclNew id env pat rhs drvs)
       } <?> "Pads newtype declaration"

-- | @obtain T a from ... using ... generator ...@
obtainDecl :: Parser PadsDecl
obtainDecl
  = do { reserved "obtain"
       ; (id,env) <- declLHS
       ; reservedOp "from"; rhs <- ptype env
       ; reserved "using"; exp <- expression
       ; genM <- optionMaybe gen
       ; return (PadsDeclObtain id env rhs exp genM)
       } <?> "Pads transform type"

-- | The name of the declared type and its type variables.
declLHS
  = do { id <- upper; env <- try $ many lower
       ; return (id,env)
       }

-- | The value argument of a declaration, if there is one, up to and including
-- the equals sign.
patLHS
  = do { p <- try $ haskellParsePatTill "="
       ; return (Just p)
       }
    <|> (reservedOp "=" >> return Nothing)

-- | A deriving clause.
derives
  = reserved "deriving" >>
    (do { q <- qualUpper; return [q] }
    <|> parens (commaSep1 qualUpper))

-------------------------------------------------------------------------------
-- * PADS TYPES

-- | A PADS type.
ptype :: Env -> Parser PadsTy
ptype env
  =  constrain env
 <|> obtain env
 <|> partition env
 <|> listTy env
 <|> value env
 <|> btype env
 <?> "Pads Pads type expression"

-- | @constrain x :: t where ...@
constrain :: Env -> Parser PadsTy
constrain env
  = do { reserved "constrain"
       ; pat <- haskellParsePatTill "::"; ty <- ptype env
       ; exp <- predic
       ; return (PConstrain pat ty exp)
       } <?> "Pads constrain type"

-- | A @where@ clause.
predic = do { reservedOp "where"; expression }
-- | A @generator@ clause.
gen    = do { reservedOp "generator"; expression }

-- | @obtain t from s using ... generator ...@
obtain :: Env -> Parser PadsTy
obtain env
  = do { reserved "obtain"; dst <- ptype env
       ; reservedOp "from"; src <- ptype env
       ; reserved "using"; exp <- expression
       ; genM <- optionMaybe gen
       ; return (PTransform src dst exp genM)
       } <?> "Pads transform type"

-- | @partition t using ...@
partition :: Env -> Parser PadsTy
partition env
  = do { reserved "partition"; ty <- ptype env
       ; reserved "using"; exp <- expression
       ; return (PPartition ty exp)
       } <?> "Pads partition type"

-- | @[t | sep]@, with an optional terminator or length.
listTy :: Env -> Parser PadsTy
listTy env
  = do { (elm,sepM) <- brackets (listInside env)
       ; termM <- listEnd env
       ; return (PList elm sepM termM)
       } <?> "Pads list type"

-- | The part of a list type inside the brackets.
listInside env
  = do { elm <- ptype env
       ; sepM <- optionMaybe (reservedOp "|" >> ptype env)
       ; return (elm,sepM)
       }

-- | @terminator t@ or @length n@.
listEnd env
  = optionMaybe
    (  do {reservedOp "terminator"; t<-ptype env; return (LTerm t)}
   <|> do {reservedOp "length"; e<-expression; return (LLen e)})

-- | @value ... :: t@
value env
  = do { reserved "value"
       ; exp <- expression; reservedOp "::"
       ; ty <- ptype env
       ; return (PValue exp ty)
       }


-- | A type applied to types and to an expression.
btype :: Env -> Parser PadsTy
btype env
  = try $ do
       { ty <- etype env; tys <- many (atype env)
       ; expM <- optionMaybe (try expression);
       ; if length tys==0 && expM == Nothing
         then return ty
         else return (PApp (ty:tys) expM) }

-- | An atomic type, or an expression such as a literal.
etype :: Env -> Parser PadsTy
etype env = atype env
         <|> try (expression >>= (return . PExpression))

-- | An atomic type: a tuple, a list, a name or a type variable.
atype env
  =  try (tuple env)
 <|> do { (elm,sepM) <- brackets (listInside env)
        ; return (PList elm sepM Nothing)}
 <|> fmap PTycon qualUpper
 <|> fmap PTyvar (tyvar env)

-- | A tuple type. One type in parentheses is that type, and @()@ is
-- 'Language.Pads.CoreBaseTypes.Void'.
tuple :: Env -> Parser PadsTy
tuple env
  = do { tys <- parens $ option [] (commaSep1 (ptype env))
       ; case length tys of
           0 -> return (PTycon ["Void"])
           1 -> return (head tys)
           _ -> return (PTuple tys)
       }
  <?> "Pads tuple type"

-------------------------------------------------------------------------------
-- * PADS DATA DECLARATIONS

-- | The right-hand side of a data declaration.
dataRHS :: Env -> Parser PadsData
dataRHS env
  =  switchTy env
 <|> fmap PUnion (constrs env)
 <?> "Pads data type right hand side"

-- | @case ... of pattern -> constructor | ...@
switchTy :: Env -> Parser PadsData
switchTy env
  = do { reservedOp "case"; exp <- expression
       ; reservedOp "of"; brs <- branch env `sepBy1` reservedOp "|"
       ; return (PSwitch exp brs)
       } <?> "Pads switch type"

-- | One branch of a @case@ type.
branch :: Env -> Parser (Pat, BranchInfo)
branch env
  = do { pat <- haskellParsePatTill "->"; br <- constr env
       ; return (pat, br)
       } <?> "Pads switch branch"

-- | The constructors of a data type.
constrs :: Env -> Parser [BranchInfo]
constrs env = constr env `sepBy1` reservedOp "|"

-- | One constructor, with arguments or as a record. A constructor without
-- arguments stands for its own name in the input.
constr :: Env -> Parser BranchInfo
constr env
  = do { id  <- upper;
       ; do { args <- record env; predM <- optionMaybe predic
            ; return (BRecord id args predM)}
     <|> do { args <- option (mkId id) (constrArgs env)
            ; predM <- optionMaybe predic
            ; return (BConstr id args predM)}}
  where
    mkId id = [(NotStrict, PExpression (LitE (StringL id)))]
              -- Provides the expansion e.g.: Tue -> Tue "Tue"


-- | The arguments of a constructor.
constrArgs :: Env -> Parser [ConstrArg]
constrArgs env
  = many1 $ do
    { bang <- option NotStrict (reservedOp "!" >> return IsStrict)
    ; ty <- etype env
    ; return (bang,ty)
    }


-- | The fields of a record, in braces.
record :: Env -> Parser [FieldInfo]
record env
  = do { reservedOp "{"
       ; flds <- field env `sepBy` reservedOp ","
       ; reservedOp "}"
       ; return flds
       } <?> "Pads record type"

-- | One field of a record. The name may be left out.
field :: Env -> Parser FieldInfo
field env
  =  try (do { id <- (lower << reservedOp "::")
        ; ty <- ftype env
        ; predM <- optionMaybe predic
        ; genM  <- optionMaybe gen
        ; return (Just id, ty, predM, genM)
        })
 <|> try (do { id <- lower; reservedOp "="
        ; reserved "value"
        ; exp <- expression; reservedOp "::"
        ; (strict,ty) <- ftype env
        ; predM <- optionMaybe predic
        ; genM <- optionMaybe gen
        ; return (Just id, (strict, PValue exp ty), predM, genM)
        })
 <|> do { ty <- ftype env
        ; let recordid =  (case ty of
                            (strict,PConstrain (VarP name) _ _) -> Just $ nameBase name
                            otherwise -> Nothing
                          )
        ; predM <- optionMaybe predic
        ; genM <- optionMaybe gen
        ; return (recordid, ty, predM, genM)
        }
 <?>  "record field"

-- | The type of a field, with an optional strictness mark.
ftype env
  =  do { reservedOp "!"; ty <- atype env; return (IsStrict,ty)}
 <|> do { ty <- ptype env; return (NotStrict,ty)}

-------------------------------------------------------------------------------
-- * PADS NEW TYPE DECLARATIONS

-- | The right-hand side of a newtype declaration.
newRHS :: Env -> Parser BranchInfo
newRHS env
  = do { id  <- upper;
       ; do { rec <- record1 env
            ; predM <- optionMaybe predic
            ; return (BRecord id rec predM)}
     <|> do { arg <- atype env
            ; predM <- optionMaybe predic
            ; return (BConstr id [(NotStrict,arg)] predM)
            }
       }

-- | A record in which exactly one field has a name.
record1 :: Env -> Parser [FieldInfo]
record1 env
  = do { reservedOp "{"
       ; args1 <- many (ftype env << reservedOp ",")
       ; fld <- field1 env
       ; args2 <- many (reservedOp "," >> ftype env)
       ; reservedOp "}"
       ; return (map expand args1 ++ [fld] ++ map expand args2)
       } <?> "Pads newtype record"
  where
    expand fty = (Nothing, fty, Nothing, Nothing)

-- | The named field of a newtype record.
field1 :: Env -> Parser FieldInfo
field1 env
  = do { id <- lower; reservedOp "::"; ty <- ptype env
       ; predM <- optionMaybe predic
       ; genM <- optionMaybe gen
       ; return (Just id, (NotStrict,ty), predM, genM)
       }

-------------------------------------------------------------------------------
-- * HASKELL IN PADS DECLARATIONS

-- | A Haskell expression, or a literal.
expression :: Parser Exp
expression =  haskellExp
          <|> literal

-- | A Haskell expression in @\<|@ and @|>@.
haskellExp :: Parser Exp
haskellExp = do { reservedOp "<|"
                ; haskellParseExpTill "|>"
                }
          <?> "Pads Haskell expression"


-- | Parse the string as a Haskell expression.
haskellParseExp :: String -> Parser Exp
haskellParseExp str = case LHM.parseExp str of
                        Left err    -> parserZero
                        Right expTH -> return expTH

-- | A Haskell expression that ends at the given operator.
haskellParseExpTill :: String -> Parser Exp
haskellParseExpTill op = do { str <- manyTill anyChar (reservedOp op)
                            ; haskellParseExp str
                            }

-- | Parse the string as a Haskell pattern.
haskellParsePat :: String -> Parser Pat
haskellParsePat str = case LHM.parsePat str of
                        Left err    -> parserZero
                        Right patTH -> return patTH

-- | A Haskell pattern that ends at the given operator.
haskellParsePatTill :: String -> Parser Pat
haskellParsePatTill op = do { str <- manyTill anyChar (reservedOp op)
                            ; haskellParsePat str
                            }


-- | A literal or a name, as an expression.
literal :: Parser Exp
literal =  fmap (LitE . CharL) (try charLiteral)
       <|> reLiteral
       <|> fmap (LitE . StringL) stringLiteral
       <|> fmap (LitE . IntegerL) (try integer)
       <|> fmap (VarE . mkName . qName) qualLower
       <|> fmap (ConE . mkName . qName) qualUpper
       <?> "Pads literal"

-- | A regular expression in single quotes, as an expression.
reLiteral :: Parser Exp
reLiteral = do { reservedOp reMark
               ; str <- manyTill anyChar (reservedOp reMark)
               ; return (ConE (mkName "RE") `AppE` LitE (StringL str))
               }
-- | The quote around a regular expression.
reMark = "'"

-- | A literal or a name, as a pattern.
literalPat :: Parser Pat
literalPat =  fmap (LitP . CharL) (try charLiteral)
       <|> reLiteralPat
       <|> fmap (LitP . StringL) stringLiteral
       <|> fmap (LitP . IntegerL) (try integer)
       <|> fmap (VarP . mkName . qName) qualLower
       <|> fmap ((\n -> ConP n [] []) . mkName . qName) qualUpper
       <?> "Pads literal"

-- | A regular expression in single quotes, as a pattern.
reLiteralPat :: Parser Pat
reLiteralPat = do { reservedOp reMark
               ; str <- manyTill anyChar (reservedOp reMark)
               ; return (ConP (mkName "RE") [] [LitP (StringL str)])
               }

-- | A name with an optional module name, starting in upper case or in lower
-- case.
qualUpper, qualLower :: Parser QString
qualUpper = try (upper `sepBy1` reservedOp ".")
qualLower = try $ do { prefix <- many (upper << reservedOp ".")
                     ; final <- lower
                     ; return (prefix ++ [final])
                     }

-- | A name that starts with an upper case letter.
upper :: Parser String
upper = try $ do { id <- identifier
                 ; guard $ isUpper (head id)
                 ; return id}

-- | A name that starts with a lower case letter.
lower :: Parser String
lower = try $ do { id <- identifier
                 ; guard $ isLower (head id)
                 ; return id}

-- | A type variable that is in scope.
tyvar env = try $ do { v <- lower
                     ; guard (v `elem` env)
                     ; return v }

-------------------------------------------------------------------------------
-- * LEXER

-- | Run two parsers and return the result of the first.
p << q = do {x<-p;q;return x}


-- | The lexer: Haskell style, with the words and operators of PADS reserved.
lexer :: PT.TokenParser ()
lexer = PT.makeTokenParser (haskellStyle
  { reservedOpNames = ["=", "=>", "{", "}", "::", "<|", "|>", "|", reMark, "." ],
    reservedNames   = ["data", "type", "newtype", "old", "existing", "deriving",
                       "using", "where", "terminator", "length", "of", "from",
                       "case", "constrain", "obtain", "partition","value","generator" ]})

-- | White space and comments.
whiteSpace    = PT.whiteSpace  lexer
-- | An identifier.
identifier    = PT.identifier  lexer
-- | An operator.
operator      = PT.operator    lexer
-- | The given reserved word.
reserved      = PT.reserved    lexer
-- | The given reserved operator.
reservedOp    = PT.reservedOp  lexer
-- | A character literal.
charLiteral   = PT.charLiteral lexer
-- | A string literal.
stringLiteral = PT.stringLiteral  lexer
-- | An integer literal.
integer       = PT.integer     lexer
-- | One or more items with commas between them.
commaSep1     = PT.commaSep1   lexer
-- | An item in parentheses.
parens        = PT.parens      lexer
-- | An item in braces.
braces        = PT.braces      lexer
-- | An item in square brackets.
brackets      = PT.brackets    lexer
