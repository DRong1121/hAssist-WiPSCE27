{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE FlexibleInstances #-}
module AST where

import Prelude hiding ((<>))
import qualified Prelude as P
import Text.PrettyPrint
import Data.List (intercalate)

import Debug.Trace
import qualified Data.Set as S

class Choice l a | a -> l where
  choose :: Int -> l -> a -> a -> a

type VarId = String

data Fun l
  = FunId String
  | FChoose Int l (Fun l) (Fun l)
  deriving (Eq)

instance Eq l => Choice l (Fun l) where
  choose n _ f1 f2
     | f1 == f2   = f1
  choose n msg f1 f2  = FChoose n msg f1 f2


data Expr l
  = Add (Expr l) (Expr l)
  | Mul (Expr l) (Expr l)
  | Sub (Expr l) (Expr l)
  | Div (Expr l) (Expr l)
  | FDiv (Expr l) (Expr l)
  | Mod (Expr l) (Expr l)
  | Exp (Expr l) (Expr l)
  | Equ (Expr l) (Expr l)
  | LessThan (Expr l) (Expr l)
  | GreaterThan (Expr l) (Expr l)
  | GreaterThanEquals (Expr l) (Expr l)
  | LessThanEquals (Expr l) (Expr l)
  | NotEquals (Expr l) (Expr l)
  | Xor (Expr l) (Expr l)
  | BAnd (Expr l) (Expr l)
  | And (Expr l) (Expr l)
  | Or (Expr l) (Expr l)
  | Not (Expr l)
  | UPlus (Expr l)
  | UMinus (Expr l)
  | Lit Int
  | FLit Float
  | SLit String
  | NoneLit
  | Var VarId
  | Call (Fun l) [Expr l]
  | Field (Expr l) String
  | Tuple [Expr l]
  | EChoose Int l (Expr l) (Expr l)
  deriving (Eq)

inputCall :: Expr l
inputCall = Call (FunId "input") []

input1Call :: Expr l -> Expr l
input1Call e = Call (FunId "input") [e]

intCall :: Expr l -> Expr l
intCall e = Call (FunId "int") [e]

data Sign a = Pos a | Neg a
  deriving (Eq, Ord)

instance Eq l => Choice l (Expr l) where
  choose n msg e1 e2
    =  go  S.empty n msg e1 e2
    where
      go s n msg e1 e2
        | e1 == e2  =  e1
      go s n msg e1 e2
        | S.member (Pos n) s  =  e2
        | S.member (Neg n) s  =  e1
      go s n msg (Add e1 e2) (Add e3 e4)
        = Add (go s n msg e1 e3) (go s n msg e2 e4)
      go s n msg (Div e1 e2) (Div e3 e4)
        = Div (go s n msg e1 e3) (go s n msg e2 e4)
      go s n msg (FDiv e1 e2) (FDiv e3 e4)
        = FDiv (go s n msg e1 e3) (go s n msg e2 e4)
      go s n msg (Mod e1 e2) (Mod e3 e4)
        = Mod (go s n msg e1 e3) (go s n msg e2 e4)
      go s n msg (Xor e1 e2) (Xor e3 e4)
        = Xor (go s n msg e1 e3) (go s n msg e2 e4)
      go s n msg (BAnd e1 e2) (BAnd e3 e4)
        = BAnd (go s n msg e1 e3) (go s n msg e2 e4)
      go s n msg (And e1 e2) (And e3 e4)
        = And (go s n msg e1 e3) (go s n msg e2 e4)
      go s n msg (Or e1 e2) (Or e3 e4)
        = Or (go s n msg e1 e3) (go s n msg e2 e4)
      go s n msg (LessThan e1 e2) (LessThan e3 e4)
        = LessThan (go s n msg e1 e3) (go s n msg e2 e4)
      go s n msg (GreaterThan e1 e2) (GreaterThan e3 e4)
        = GreaterThan (go s n msg e1 e3) (go s n msg e2 e4)
      go s n msg (GreaterThanEquals e1 e2) (GreaterThanEquals e3 e4)
        = GreaterThanEquals (go s n msg e1 e3) (go s n msg e2 e4)
      go s n msg (LessThanEquals e1 e2) (LessThanEquals e3 e4)
        = LessThanEquals (go s n msg e1 e3) (go s n msg e2 e4)
      go s n msg (NotEquals e1 e2) (NotEquals e3 e4)
        = NotEquals (go s n msg e1 e3) (go s n msg e2 e4)
      go s n msg (UMinus e1) (UMinus e3)
        = UMinus (go s n msg e1 e3)
      go s n msg (Not e1) (Not e3)
        = Not (go s n msg e1 e3)
      go s n msg (Call f [e1]) e2
        | e1 == e2  =  Call (choose n msg f (FunId "$$id$$")) [e1]
      go s n msg e2 (Call f [e1])
        | e1 == e2  =  Call (choose n msg (FunId "$$id$$") f) [e1]
      go s n msg (Call n1 es1) (Call n2 es2)
        | length es1 == length es2  =  Call (choose n msg n1 n2) (zipWith (go s n msg) es1 es2)
      go s n msg (EChoose m1 msg1 e1 e2) (EChoose m2 msg2 e3 e4)
        | m1 == m2  = go' s m1 msg1 (go (S.insert (Neg m1) s) n msg e1 e3) (go (S.insert (Pos m1) s) n msg e2 e4)
                    where go' s m1 msg1 e1 e2
                           | e1 == e2   =  e1
                           | otherwise  =  EChoose m1 msg1 e1 e2
      go s n msg (EChoose n' msg' e1 _)  e3
        | n == n'  = go s n msg e1 e3
      go s n msg e1 (EChoose n' msg' _ e3)
        | n == n'   = go s n msg e1 e3
      go s n1 msg1 e1 (EChoose n2 msg2 e2 e3)
        | e1 == e3  = go s n1 msg1 e1 e2
      go s n1 msg1 (EChoose n2 msg2 e1 e2) e3
        | e1 == e3  = go s n2 msg2 e1 e2
      go s n msg e1 e2
        = EChoose n msg e1 e2

  -- x \1/ (y \2/ x) -> x \1/ y
  -- (x \2/ y) \1/ x -> x \2/ y


data Stmt l
  = Block [Stmt l]
  | VarId := Expr l
  | Expr (Expr l)
  | Pass
  | Break
  | Continue
  | AnnAssign (Expr l) (Expr l)
  | Conditional [(Expr l, Stmt l)] (Maybe (Stmt l))
  | While (Expr l) (Stmt l)
  | SChoose Int l (Stmt l) (Stmt l)
  deriving (Eq)

printStmt :: [Expr l] -> Stmt l
printStmt es = Expr (Call (FunId "print") es)

instance Eq l => Choice l (Stmt l) where
  choose n _ s1 s2
    | s1 == s2 = s1
  choose n msg (x := e1) (y := e2)
     | x == y  =  x := (choose n msg e1 e2)
  choose n msg (Expr e1) (Expr e2)
     = Expr (choose n msg e1 e2)
  choose n msg (While c1 b1) (While c2 b2)
     = While (choose n msg c1 c2) (choose n msg b1 b2)
  choose n msg s1 s2
     = SChoose n msg s1 s2



-- * Normalization

normalizeF :: Eq l => S.Set (Sign Int) -> Fun l -> Fun l
normalizeF _ (FunId s)           = FunId s
normalizeF i (FChoose n l f1 f2)
  | S.member (Neg n) i = normalizeF i f1
  | S.member (Pos n) i = normalizeF i f2
  | otherwise          = choose n l 
                           (normalizeF (S.insert (Neg n) i) f1) 
                           (normalizeF (S.insert (Pos n) i) f2)

normalizeE :: Eq l => S.Set (Sign Int) -> Expr l -> Expr l
normalizeE i (Add e1 e2)             = Add (normalizeE i e1) (normalizeE i e2)
normalizeE i (Mul e1 e2)             = Mul (normalizeE i e1) (normalizeE i e2)
normalizeE i (Sub e1 e2)             = Sub (normalizeE i e1) (normalizeE i e2)
normalizeE i (Div e1 e2)             = Div (normalizeE i e1) (normalizeE i e2)
normalizeE i (FDiv e1 e2)            = FDiv (normalizeE i e1) (normalizeE i e2)
normalizeE i (Mod e1 e2)             = Mod (normalizeE i e1) (normalizeE i e2)
normalizeE i (Exp e1 e2)             = Exp (normalizeE i e1) (normalizeE i e2)
normalizeE i (Equ e1 e2)             = Equ (normalizeE i e1) (normalizeE i e2)
normalizeE i (LessThan e1 e2)        = LessThan (normalizeE i e1) (normalizeE i e2)
normalizeE i (GreaterThan e1 e2)     = GreaterThan (normalizeE i e1) (normalizeE i e2)
normalizeE i (LessThanEquals e1 e2)  = LessThanEquals (normalizeE i e1) (normalizeE i e2)
normalizeE i (GreaterThanEquals e1 e2) = GreaterThanEquals (normalizeE i e1) (normalizeE i e2)
normalizeE i (NotEquals e1 e2)       = NotEquals (normalizeE i e1) (normalizeE i e2)
normalizeE i (Xor e1 e2)             = Xor (normalizeE i e1) (normalizeE i e2)
normalizeE i (BAnd e1 e2)            = BAnd (normalizeE i e1) (normalizeE i e2)
normalizeE i (And e1 e2)             = And (normalizeE i e1) (normalizeE i e2)
normalizeE i (Or e1 e2)              = Or (normalizeE i e1) (normalizeE i e2)
normalizeE i (Not e)                 = Not (normalizeE i e)
normalizeE i (UMinus e)              = UMinus (normalizeE i e)
normalizeE i (UPlus e)               = UPlus (normalizeE i e)
normalizeE i (Field e f)             = Field (normalizeE i e) f
normalizeE i (Tuple es)              = Tuple (map (normalizeE i) es)
normalizeE i (Call f args)           = Call (normalizeF i f) (map (normalizeE i) args)
normalizeE i (EChoose n l e1 e2)     
  | S.member (Neg n) i = normalizeE i e1
  | S.member (Pos n) i = normalizeE i e2
  | otherwise          = choose n l 
                           (normalizeE (S.insert (Neg n) i) e1) 
                           (normalizeE (S.insert (Pos n) i) e2)
normalizeE _ e                       = e

normalizeS :: Eq l => S.Set (Sign Int) -> Stmt l -> Stmt l
normalizeS i (Block ss)              = Block (map (normalizeS i) ss)
normalizeS i (v := e)                = v := normalizeE i e
normalizeS i (Expr e)                = Expr (normalizeE i e)
normalizeS _ Pass                    = Pass
normalizeS _ Break                   = Break
normalizeS _ Continue                = Continue
normalizeS i (AnnAssign e1 e2)       = AnnAssign (normalizeE i e1) (normalizeE i e2)
normalizeS i (Conditional guards end) = Conditional (map (\(e,s) -> (normalizeE i e, normalizeS i s)) guards)
                                                    (fmap (normalizeS i) end)
normalizeS i (While c body)          = While (normalizeE i c) (normalizeS i body)
normalizeS i (SChoose n l s1 s2)
  | S.member (Neg n) i = normalizeS i s1
  | S.member (Pos n) i = normalizeS i s2
  | otherwise          = choose n l 
                           (normalizeS (S.insert (Neg n) i) s1) 
                           (normalizeS (S.insert (Pos n) i) s2)

-- * Hierarchical Show

ind :: Int -> String
ind n = replicate (2 * n) ' '

node :: Int -> String -> [String] -> [String]
node n label children = (ind n ++ label) : children

showLinesF :: Show l => Int -> Fun l -> [String]
showLinesF n (FunId s)           = [ind n ++ "FunId " ++ show s]
showLinesF n (FChoose i l f1 f2) = node n ("FChoose " ++ show i ++ " " ++ show l)
                                     (showLinesF (n+1) f1 ++ showLinesF (n+1) f2)

showLinesE :: Show l => Int -> Expr l -> [String]
showLinesE n (Lit i)               = [ind n ++ "Lit " ++ show i]
showLinesE n (FLit f)              = [ind n ++ "FLit " ++ show f]
showLinesE n (SLit s)              = [ind n ++ "SLit " ++ show s]
showLinesE n NoneLit                = [ind n ++ "NoneLit"]
showLinesE n (Var v)               = [ind n ++ "Var " ++ show v]
showLinesE n (Add e1 e2)           = node n "Add"           (showLinesE (n+1) e1 ++ showLinesE (n+1) e2)
showLinesE n (Mul e1 e2)           = node n "Mul"           (showLinesE (n+1) e1 ++ showLinesE (n+1) e2)
showLinesE n (Sub e1 e2)           = node n "Sub"           (showLinesE (n+1) e1 ++ showLinesE (n+1) e2)
showLinesE n (Div e1 e2)           = node n "Div"           (showLinesE (n+1) e1 ++ showLinesE (n+1) e2)
showLinesE n (FDiv e1 e2)          = node n "FDiv"          (showLinesE (n+1) e1 ++ showLinesE (n+1) e2)
showLinesE n (Mod e1 e2)           = node n "Mod"           (showLinesE (n+1) e1 ++ showLinesE (n+1) e2)
showLinesE n (Exp e1 e2)           = node n "Exp"           (showLinesE (n+1) e1 ++ showLinesE (n+1) e2)
showLinesE n (Equ e1 e2)           = node n "Equ"           (showLinesE (n+1) e1 ++ showLinesE (n+1) e2)
showLinesE n (LessThan e1 e2)      = node n "LessThan"      (showLinesE (n+1) e1 ++ showLinesE (n+1) e2)
showLinesE n (GreaterThan e1 e2)   = node n "GreaterThan"   (showLinesE (n+1) e1 ++ showLinesE (n+1) e2)
showLinesE n (LessThanEquals e1 e2)    = node n "LessThanEquals"    (showLinesE (n+1) e1 ++ showLinesE (n+1) e2)
showLinesE n (GreaterThanEquals e1 e2) = node n "GreaterThanEquals" (showLinesE (n+1) e1 ++ showLinesE (n+1) e2)
showLinesE n (NotEquals e1 e2)     = node n "NotEquals"     (showLinesE (n+1) e1 ++ showLinesE (n+1) e2)
showLinesE n (Xor e1 e2)           = node n "Xor"           (showLinesE (n+1) e1 ++ showLinesE (n+1) e2)
showLinesE n (BAnd e1 e2)          = node n "BAnd"          (showLinesE (n+1) e1 ++ showLinesE (n+1) e2)
showLinesE n (And e1 e2)           = node n "And"           (showLinesE (n+1) e1 ++ showLinesE (n+1) e2)
showLinesE n (Or e1 e2)            = node n "Or"            (showLinesE (n+1) e1 ++ showLinesE (n+1) e2)
showLinesE n (Not e)               = node n "Not"           (showLinesE (n+1) e)
showLinesE n (UMinus e)            = node n "UMinus"        (showLinesE (n+1) e)
showLinesE n (UPlus e)             = node n "UPlus"         (showLinesE (n+1) e)
showLinesE n (Field e f)           = node n ("Field " ++ show f) (showLinesE (n+1) e)
showLinesE n (Tuple es)            = node n "Tuple"         (concatMap (showLinesE (n+1)) es)
showLinesE n (Call f args)         = node n "Call"          (showLinesF (n+1) f ++ concatMap (showLinesE (n+1)) args)
showLinesE n (EChoose i l e1 e2)   = node n ("EChoose " ++ show i ++ " " ++ show l)
                                      (showLinesE (n+1) e1 ++ showLinesE (n+1) e2)

showLinesS :: Show l => Int -> Stmt l -> [String]
showLinesS n (Block ss)              = node n "Block" (concatMap (showLinesS (n+1)) ss)
showLinesS n (v := e)                = node n (v ++ " :=") (showLinesE (n+1) e)
showLinesS n (Expr e)                = node n "Expr" (showLinesE (n+1) e)
showLinesS n Pass                    = [ind n ++ "Pass"]
showLinesS n Break                   = [ind n ++ "Break"]
showLinesS n Continue                = [ind n ++ "Continue"]
showLinesS n (AnnAssign e1 e2)       = node n "AnnAssign" (showLinesE (n+1) e1 ++ showLinesE (n+1) e2)
showLinesS n (Conditional guards end) = node n "Conditional"
                                          (concatMap showGuard guards ++ maybe [] (showLinesS (n+1)) end)
  where showGuard (e, s) = showLinesE (n+1) e ++ showLinesS (n+1) s
showLinesS n (While c body)          = node n "While" (showLinesE (n+1) c ++ showLinesS (n+1) body)
showLinesS n (SChoose i l s1 s2)     = node n ("SChoose " ++ show i ++ " " ++ show l)
                                         (showLinesS (n+1) s1 ++ showLinesS (n+1) s2)

instance Show l => Show (Fun l) where
  show = intercalate "\n" . showLinesF 0

instance Show l => Show (Expr l) where
  show = intercalate "\n" . showLinesE 0

instance Show l => Show (Stmt l) where
  show = intercalate "\n" . showLinesS 0

-- * Pretty Printing

ppFun :: Show l => Fun l -> Doc
ppFun (FunId f)              =  text f
ppFun (FChoose n msg f1 f2)  =  parens (ppFun f1 <+> text "<?" <> int n <> text (show msg) <> text "?>" <+> ppFun f2)

-- ** Pretty printing for Expr
ppExpr :: Show l => Expr l -> Doc
ppExpr (Lit n)         = int n
ppExpr (FLit f)       = float f
ppExpr (SLit s)        = text (show s)
ppExpr NoneLit         = text "None"
ppExpr (Var v)         = text v
ppExpr (Add e1 e2)     = parens (ppBinOp "+" e1 e2)
ppExpr (Mul e1 e2)     = ppBinOp "*" e1 e2
ppExpr (Sub e1 e2)     = parens (ppBinOp "-" e1 e2)
ppExpr (Div e1 e2)     = parens (ppBinOp "/" e1 e2)
ppExpr (FDiv e1 e2)    = parens (ppBinOp "//" e1 e2)
ppExpr (Mod e1 e2)     = parens (ppBinOp "%" e1 e2)
ppExpr (Exp e1 e2)     = parens (ppBinOp "**" e1 e2)
ppExpr (Equ e1 e2)     = parens (ppBinOp "==" e1 e2)
ppExpr (LessThan e1 e2) = parens (ppBinOp "<" e1 e2)
ppExpr (GreaterThan e1 e2) = parens (ppBinOp ">" e1 e2)
ppExpr (GreaterThanEquals e1 e2) = parens (ppBinOp ">=" e1 e2)
ppExpr (LessThanEquals e1 e2) = parens (ppBinOp "<=" e1 e2)
ppExpr (NotEquals e1 e2) = parens (ppBinOp "!=" e1 e2)
ppExpr (Xor e1 e2)     = parens (ppBinOp "^" e1 e2)
ppExpr (BAnd e1 e2)    = parens (ppBinOp "&" e1 e2)
ppExpr (UMinus e)      = parens (text "-" <+> ppExpr e)
ppExpr (And e1 e2)     = parens (ppBinOp "and" e1 e2)
ppExpr (Or e1 e2)      = parens (ppBinOp "or" e1 e2)
ppExpr (UPlus e)       = parens (text "not" <+> ppExpr e)
ppExpr (Call f args)   = ppFun f <> parens (hcat $ punctuate (text ", ") (map ppExpr args))
ppExpr (Field e f)     = ppExpr e <> char '.' <> text f
ppExpr (Tuple es)      = parens (hcat $ punctuate (text ", ") (map ppExpr es))
ppExpr (EChoose n msg e1 e2) = parens (ppExpr e1 <+> text "<?" <> int n <> text (show msg) <> text "?>" <+> ppExpr e2)

ppBinOp :: Show l => String -> Expr l -> Expr l -> Doc
ppBinOp op e1 e2 = ppExpr e1 <+> text op <+> ppExpr e2

-- ** Pretty printing for Stmt
ppStmt :: Show l => Stmt l -> Doc
ppStmt (Block ss)                 = vcat (map ppStmt ss)
ppStmt (v := e)                   = text v <+> text "=" <+> ppExpr e
ppStmt (Expr e)                   = ppExpr e
ppStmt Pass                       = text "pass"
ppStmt Break                      = text "break"
ppStmt Continue                   = text "continue"
ppStmt (AnnAssign e1 e2)          = ppExpr e1 <> char ':' <+> ppExpr e2
ppStmt (Conditional ((c,s):rest) end)
                                  =     (text "if" <+> ppExpr c <> char ':')
                                    $+$ (nest 4 (ppStmt s))
                                    $+$ (vcat (map ppElIf rest))
                                    $+$ (maybe empty ppElse end)
  where
    ppElIf (c,s)  =     (text "elif" <+> ppExpr c <> char ':')
                    $+$ (nest 4 (ppStmt s))
    ppElse s      =     (text "else:")
                    $+$ (nest 4 (ppStmt s))

ppStmt (While c body)             =     (text "while" <+> ppExpr c <> char ':')
                                    $+$ (nest 4 (ppStmt body))
ppStmt (SChoose n msg s1 s2)      = ppStmt s1 <+> text "<?" <> int n <> text (show msg) <> text "?>" <+> ppStmt s2

-- ** Top-level function
pretty :: Show l => Stmt l -> String
pretty = render . ppStmt

portray :: Show l => Stmt l -> IO ()
portray = putStrLn . pretty
