module Sketch where

import Prelude hiding ((<>))
import Text.PrettyPrint.HughesPJ

type Ident = String

data Expr
  = EInt Int
  | EFloat Float
  | EBool Bool
  | EVar Ident
  | EChar Char            -- character literal
  | EBinOp BinOp Expr Expr
  | EUnOp UnOp Expr
  | EIf Expr Expr Expr
  | ECall Ident [Expr]
  | ENew Ident [(Ident, Expr)]
  | EHole (Maybe Ident)   -- a “hole” like ?? or named ??h1
  | EChoice [Expr]        -- generator choices: { e1, e2, e3 }
  | EArray [Expr]                -- e.g. {'p','o','s'}
  | EField Expr Ident
  deriving (Show, Eq)

data BinOp = Add | Sub | Mul | Div | And | Or | Eq | Lt | Gt | Le | Ge | Xor | BAnd
  deriving (Show, Eq)

data UnOp = Not | Neg
  deriving (Show, Eq)

data Stmt
  = SDecl Type Ident (Maybe Expr)
  | SAssign Ident Expr
  | SIf Expr [Stmt] [Stmt]
  | SWhile Expr [Stmt]
  | SReturn Expr
  | SBlock [Stmt]
  | SAssert Expr
  | SMinimize Expr
  | SFor Ident Expr Expr [Stmt]
  | SExpr Expr                 -- expression statement
  | SBreak
  | SContinue
  deriving (Show, Eq)

data FuncDef = FuncDef
  { fName :: Ident
  , fParams :: [(Ident, Type)]
  , fReturn :: Type
  , fBody :: [Stmt]
  , fImplements :: Maybe Ident 
  } deriving (Show, Eq)

data TopLevel
  = TLPragma String                   -- e.g. pragma options "--bnd-unroll-amnt 64 ..."
  | TLInclude FilePath                -- e.g. #include "multiTypeLib.c"
  | TLGlobal Ident Type (Maybe Expr)  -- e.g. int totalCost = 0;
  | TLFunc FuncDef                    -- function definition
  deriving (Show, Eq)

data Program = Program
  { pTopLevels :: [TopLevel]
  } deriving (Show, Eq)

data Type
  = TInt
  | TBool
  | TChar
  | TBit 
  | TVoid
  | TArray Type (Maybe Int) 
  | TStruct Ident 
  deriving (Show, Eq)


ppExpr :: Expr -> Doc
ppExpr e = case e of
  EInt n        -> int n
  EFloat f      -> float f
  EBool True    -> text "true"
  EBool False   -> text "false"
  EChar '\\'    -> quotes (text "\\\\")
  EChar '\''    -> quotes (text "\\'")
  EChar c       -> quotes (char c)
  EVar x        -> text x
  EBinOp op a b -> ppExpr a <+> ppBinOp op <+> ppExpr b
  EUnOp op a    -> ppUnOp op <> ppExpr a
  EIf c t f     -> text "(" <> ppExpr c
                     <+> text "?" <+> ppExpr t
                     <+> text ":" <+> ppExpr f <> text ")"
  ECall f args  -> text f <> parens (hcat (punctuate comma (map ppExpr args)))
  ENew name fields ->
    text "new" <+> text name <> parens (hcat (punctuate comma [text k <+> equals <+> ppExpr v | (k,v) <- fields]))
  EHole mname   -> case mname of
                     Nothing -> text "??"
                     Just n  -> text ("??" ++ n)
  EChoice es    -> braces (hcat (punctuate comma (map ppExpr es)))
  EArray elems ->
    braces (hcat (punctuate comma (map ppExpr elems)))
  EField base field ->
    ppExpr base <> text "." <> text field


ppBinOp :: BinOp -> Doc
ppBinOp op = text $ case op of
  Add -> "+"
  Sub -> "-"
  Mul -> "*"
  Div -> "/"
  And -> "&&"
  Or  -> "||"
  Eq  -> "=="
  Lt  -> "<"
  Gt  -> ">"
  Le  -> "<="
  Ge  -> ">="
  Xor -> "^"
  BAnd -> "&"
  
ppUnOp :: UnOp -> Doc
ppUnOp op = text $ case op of
  Not -> "!"
  Neg -> "-"

ppStmt :: Int -> Stmt -> Doc
ppStmt indent stmt = nest indent $
  case stmt of
    SDecl ty name mInit ->
      let base = ppType ty <+> text name
      in case mInit of
           Nothing -> base <> semi
           Just e  -> base <+> equals <+> ppExpr e <> semi
    SAssign x e   -> text x <+> equals <+> ppExpr e <> semi
    SIf c t e     ->
      text "if" <+> parens (ppExpr c) <+> lbrace $+$
      vcat (map (ppStmt (indent + 2)) t) $+$
      nest indent rbrace $+$
      (if null e then empty
       else text "else" <+> lbrace $+$ vcat (map (ppStmt (indent + 2)) e)
            $+$ nest indent rbrace)
    SWhile c body ->
      text "while" <+> parens (ppExpr c) <+> lbrace $+$
      vcat (map (ppStmt (indent + 2)) body) $+$
      nest indent rbrace
    SFor i s e body ->
      text "for" <+> parens (hcat [text i, text " = ", ppExpr s, semi, ppExpr e]) <+>
      lbrace $+$ vcat (map (ppStmt (indent + 2)) body) $+$
      nest indent rbrace
    SReturn e     -> text "return" <+> ppExpr e <> semi
    SBlock ss     -> lbrace $+$ vcat (map (ppStmt (indent + 2)) ss) $+$ nest indent rbrace
    SAssert e     -> text "assert" <> parens (ppExpr e) <> semi
    SMinimize e   -> text "minimize" <> parens (ppExpr e) <> semi
    SExpr e       -> ppExpr e <> semi
    SBreak        -> text "break" <> semi
    SContinue     -> text "continue" <> semi

ppFuncDef :: FuncDef -> Doc
ppFuncDef f =
  ppType (fReturn f)
  <+> text (fName f)
  <> parens (hsep (punctuate comma (map ppParam (fParams f))))
  <+> maybe empty (\impl -> text "implements" <+> text impl) (fImplements f)
  <+> lbrace
  $+$ nest 2 (vcat (map (ppStmt 0) (fBody f)))
  $+$ rbrace
  where
    ppParam (x, t) = ppType t <+> text x

ppProgram :: Program -> Doc
ppProgram (Program tops) =
  vcat (map ppTopLevel tops)

ppTopLevel :: TopLevel -> Doc
ppTopLevel tl = case tl of
  TLPragma s ->
    text "pragma options" <+> doubleQuotes (text s) <> semi
  TLInclude path ->
    text "#include" <+> doubleQuotes (text path)
  TLGlobal name ty mexpr ->
    ppType ty <+> text name <>
      maybe empty (\e -> space <> equals <+> ppExpr e) mexpr <> semi
  TLFunc fdef ->
    ppFuncDef fdef

ppType :: Type -> Doc
ppType t = case t of
  TInt     -> text "int"
  TBool    -> text "bool"
  TChar    -> text "char"
  TBit     -> text "bit"
  TVoid    -> text "void"
  TArray el sz  -> ppType el <> brackets (maybe empty int sz)
  TStruct name  -> text name

renderExample :: String
renderExample = render (ppProgram exampleProgram)


exampleProgram :: Program
exampleProgram = Program
  [ TLPragma "--bnd-unroll-amnt 64 --bnd-arr-size 64 --bnd-inbits 7"
  , TLInclude "multiTypeLib.c"
  , TLGlobal "totalCost" TInt (Just (EInt 0))
  ]
