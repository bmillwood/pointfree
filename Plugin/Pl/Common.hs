module Plugin.Pl.Common (
        Fixity(..), Expr(..), Pattern(..), Decl(..), TopLevel(..),
        bt, sizeExpr, mapTopLevel, mapTopLevel', getExpr,
        fixities, fixityMap, lookupFix,
        todo, nameString, qnameString,
        comp, flip', id', const', scomb, cons, nil, fix', if', readM,
        makeList, getList,
        Assoc(..),
        module Data.Maybe,
        module Control.Arrow,
        module Data.List,
        module Control.Monad,
        module GHC.Base
    ) where

import Data.Maybe (isJust, fromJust)
import Data.List (intersperse, minimumBy)
import qualified Data.Map as M

import Control.Monad
import Control.Arrow (first, second, (***), (&&&), (|||), (+++))

import Language.Haskell.Exts (Assoc(..))
import qualified Language.Haskell.Exts as HSE

import GHC.Base (assert)


-- The rewrite rules can be found at the end of the file Rules.hs

-- Not sure if passing the information if it was used as infix or prefix
-- is worth threading through the whole thing is worth the effort,
-- but it stays that way until the prettyprinting algorithm gets more
-- sophisticated.
data Fixity = Pref | Inf deriving Show

instance Eq Fixity where
  _ == _ = True

instance Ord Fixity where
  compare _ _ = EQ

data Expr
  = Var Fixity String
  | Lambda Pattern Expr
  | App Expr Expr
  | Let [Decl] Expr
  deriving (Eq, Ord, Show)

data Pattern
  = PVar String 
  | PCons Pattern Pattern
  | PTuple Pattern Pattern
  deriving (Eq, Ord, Show)

data Decl = Define { 
  declName :: String, 
  declExpr :: Expr
} deriving (Eq, Ord, Show)

data TopLevel = TLD Bool Decl | TLE Expr deriving (Eq, Ord, Show)

mapTopLevel :: (Expr -> Expr) -> TopLevel -> TopLevel
mapTopLevel f tl = case getExpr tl of (e, c) -> c $ f e

mapTopLevel' :: Functor f => (Expr -> f Expr) -> TopLevel -> f TopLevel
mapTopLevel' f tl = case getExpr tl of (e, c) -> fmap c $ f e

getExpr :: TopLevel -> (Expr, Expr -> TopLevel)
getExpr (TLD True (Define foo e)) = (Let [Define foo e] (Var Pref foo), 
                                     \e' -> TLD False $ Define foo e')
getExpr (TLD False (Define foo e)) = (e, \e' -> TLD False $ Define foo e')
getExpr (TLE e)      = (e, TLE)

sizeExpr :: Expr -> Int
sizeExpr (Var _ _) = 1
sizeExpr (App e1 e2) = sizeExpr e1 + sizeExpr e2 + 1
sizeExpr (Lambda _ e) = 1 + sizeExpr e
sizeExpr (Let ds e) = 1 + sum (map sizeDecl ds) + sizeExpr e where
  sizeDecl (Define _ e') = 1 + sizeExpr e'

comp, flip', id', const', scomb, cons, nil, fix', if' :: Expr
comp   = Var Inf  "."
flip'  = Var Pref "flip"
id'    = Var Pref "id"
const' = Var Pref "const"
scomb  = Var Pref "ap"
cons   = Var Inf  ":"
nil    = Var Pref "[]"
fix'   = Var Pref "fix"
if'    = Var Pref "if'"

makeList :: [Expr] -> Expr
makeList = foldr (\e1 e2 -> cons `App` e1 `App` e2) nil

-- Modularity is a drag
getList :: Expr -> ([Expr], Expr)
getList (c `App` x `App` tl) | c == cons = first (x:) $ getList tl
getList e = ([],e)

bt :: a
bt = undefined

todo :: (Functor e, Show (e ())) => e a -> r
todo thing = error ("pointfree: not supported: " ++ show (fmap (const ()) thing))

nameString :: HSE.Name a -> (Fixity, String)
nameString (HSE.Ident _ s) = (Pref, s)
nameString (HSE.Symbol _ s) = (Inf, s)

qnameString :: HSE.QName a -> (Fixity, String)
qnameString (HSE.Qual _ m n) = fmap ((HSE.prettyPrint m ++ ".") ++) (nameString n)
qnameString (HSE.UnQual _ n) = nameString n
qnameString (HSE.Special _ sc) = case sc of
  HSE.UnitCon _ -> (Pref, "()")
  HSE.ListCon _ -> (Pref, "[]")
  HSE.FunCon _ -> (Inf, "->")
  HSE.TupleCon _ HSE.Boxed n -> (Inf, replicate (n-1) ',')
  HSE.TupleCon{} -> todo sc
  HSE.Cons _ -> (Inf, ":")
  HSE.UnboxedSingleCon{} -> todo sc
  HSE.ExprHole{} -> todo sc

-- Shared by the parser and the pretty-printer, so that they agree.
fixities :: [HSE.Fixity]
fixities = HSE.baseFixities

fixityMap :: M.Map String (Assoc (), Int)
fixityMap = M.fromList
  [ (snd (qnameString qname), (assoc, prec))
  | HSE.Fixity assoc prec qname <- fixities
  ]

-- Takes a name as it appears in Var, i.e. as given by qnameString, so without
-- backticks or parentheses.
lookupFix :: String -> (Assoc (), Int)
lookupFix str = M.findWithDefault (AssocLeft (), 9) str fixityMap

-- This was previously generalized to Monad, but now the right type is MonadFail,
-- but different versions of GHC need different imports / constraints, but we only
-- actually use it with Maybe anyway.
readM :: (Read a) => String -> Maybe a
readM s = case [x | (x,t) <- reads s, ("","")  <- lex t] of
            [x] -> return x
            []  -> fail "readM: No parse."
            _   -> fail "readM: Ambiguous parse."

