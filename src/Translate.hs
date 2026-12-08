{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}

module Translate where

import Control.Monad.State
import Control.Monad.Reader
import qualified AST as P
import Sketch
import Variables
import qualified Data.Set as S
import Data.Char (isAscii)

data S = MkS { _unknownFuns :: S.Set (String, Int), _nondetFuns :: [FuncDef] }

type M = ReaderT (S.Set Int, S.Set Int) (State S)

process :: P.Stmt l -> [(Int,String)] -> [(Int,Bool)] -> P.Stmt l -> Program
process sp l fixedChoices rp = 
     Program $
       [ TLPragma "--bnd-unroll-amnt 64 --bnd-arr-size 64 --bnd-inbits 7"
       , TLInclude "multiTypeLib.c"
       , TLGlobal "totalCost" TInt (Just (EInt 0))
       ]
       ++ inits
       ++ map (TLFunc . generateChoiceFunction fixedChoices) l 
       ++ map (TLFunc . generateUnknownFunction) (S.toList ufs)
       ++ map TLFunc ndfs
       ++ [ TLFunc (generateResetChoices l)
          , TLFunc (generateSetChoices l)
          , TLFunc (generateCalculateCosts l)
          , TLFunc (generateReferenceDriver)
          , TLFunc (generateStudentDriver)
          , TLFunc (generateReference (variablesS rp) rs)
          , TLFunc (generateStudent (variablesS sp) ss)
          ]
   where
     ((ss,rs), MkS ufs ndfs) = 
        runState (runReaderT ((,) <$> translateStmt sp <*> translateStmt rp) (S.empty, S.empty))
                 (MkS { _unknownFuns = S.empty, _nondetFuns = []})
     inits = [TLGlobal (choiceVar i) TBit (Just (EInt 0)) | i <- l]

mkChoice' :: Int -> M Expr
mkChoice' n  = return $ ECall (choiceFun n) []

choiceFun :: Int -> Ident
choiceFun n = "choice" ++ show n

choiceVar :: (Int, String) -> Ident
choiceVar (n,msg) = "choice" ++ show n ++ ('_':msg) ++ "_selected"

translateExpr :: P.Expr l -> M Expr
translateExpr (P.Mul e1 e2) = 
  (\e1' e2' -> ECall "binOpMT" [e1', e2', EVar "MUL_OP"]) <$> translateExpr e1 <*> translateExpr e2
translateExpr (P.Add e1 e2) = 
  (\e1' e2' -> ECall "binOpMT" [e1', e2', EVar "ADD_OP"]) <$> translateExpr e1 <*> translateExpr e2
translateExpr (P.Sub e1 e2) = 
  (\e1' e2' -> ECall "binOpMT" [e1', e2', EVar "SUB_OP"]) <$> translateExpr e1 <*> translateExpr e2
translateExpr (P.Div e1 e2) = 
  (\e1' e2' -> ECall "binOpMT" [e1', e2', EVar "DIV_OP"]) <$> translateExpr e1 <*> translateExpr e2
translateExpr (P.FDiv e1 e2) = 
  (\e1' e2' -> ECall "binOpMT" [e1', e2', EVar "FLOORDIV_OP"]) <$> translateExpr e1 <*> translateExpr e2
translateExpr (P.Mod e1 e2) = 
  (\e1' e2' -> ECall "binOpMT" [e1', e2', EVar "MOD_OP"]) <$> translateExpr e1 <*> translateExpr e2
translateExpr (P.Exp e1 e2) = 
  (\e1' e2' -> ECall "binOpMT" [e1', e2', EVar "POW_OP"]) <$> translateExpr e1 <*> translateExpr e2
translateExpr (P.Equ e1 e2) = 
  (\e1' e2' -> ECall "equalityCompareMT" [e1', e2']) <$> translateExpr e1 <*> translateExpr e2
translateExpr (P.LessThan e1 e2) =
  (\e1' e2' -> ECall "compareMT" [e1', e2', EVar "COMP_LT"]) <$> translateExpr e1 <*> translateExpr e2
translateExpr (P.GreaterThan e1 e2) =
  (\e1' e2' -> ECall "compareMT" [e1', e2', EVar "COMP_GT"]) <$> translateExpr e1 <*> translateExpr e2
translateExpr (P.LessThanEquals e1 e2) =
  (\e1' e2' -> ECall "compareMT" [e1', e2', EVar "COMP_LTE"]) <$> translateExpr e1 <*> translateExpr e2
translateExpr (P.GreaterThanEquals e1 e2) =
  (\e1' e2' -> ECall "compareMT" [e1', e2', EVar "COMP_GTE"]) <$> translateExpr e1 <*> translateExpr e2
translateExpr (P.NotEquals e1 e2) =
  (\e1' e2' -> ECall "compareMT" [e1', e2', EVar "COMP_NOTEQ"]) <$> translateExpr e1 <*> translateExpr e2
translateExpr (P.Xor e1 e2) =
  (\e1' e2' -> ECall "xorMT" [e1', e2']) <$> translateExpr e1 <*> translateExpr e2
translateExpr (P.BAnd e1 e2) =
  (\e1' e2' -> ECall "bandMT" [e1', e2']) <$> translateExpr e1 <*> translateExpr e2
translateExpr (P.And e1 e2) =
  (\e1' e2' -> ECall "andMT" [e1', e2']) <$> translateExpr e1 <*> translateExpr e2
translateExpr (P.Or e1 e2) =
  (\e1' e2' -> ECall "orMT" [e1', e2']) <$> translateExpr e1 <*> translateExpr e2
translateExpr (P.Not e) =
  (\ e' -> ECall "notMT" [e']) <$> translateExpr e
translateExpr (P.UMinus e) =
  (\ e' -> ECall "negateMT" [e']) <$> translateExpr e
translateExpr (P.UPlus e) = translateExpr e -- dropping redundant unary plus
translateExpr (P.Lit n) = pure $
  ENew "MultiType"
        [ ("val", EInt n)
        , ("flag", EVar "INTEGER")
        ]
translateExpr (P.FLit f) = pure $
  ENew "MultiType"
        [ ("fval", EFloat f)
        , ("flag", EVar "FLOAT")
        ]
translateExpr P.NoneLit = pure $
  ENew "MultiType"
        [ ("flag", EVar "NONE")
        ]
translateExpr (P.SLit s) = pure $
  ENew "MultiType"
        [ ("str", mkMTString s)
        , ("flag", EVar "STRING")
        ]
  where
    mkMTString :: String -> Expr
    mkMTString str =
      ENew "MTString"
            [ ("sVals", EArray (map (EChar . normalize) str))
            , ("len", EInt (fromIntegral (length str)))
            ]
    normalize :: Char -> Char
    normalize c
      | isAscii c  =  c
      | otherwise  =  '#'
translateExpr (P.Var x) =
  pure (EVar x)
translateExpr (P.Call f es) = do
  traverse translateExpr es >>= translateCall f
translateExpr (P.Field e f) =
  (\e' -> EField e' f) <$> translateExpr e
translateExpr (P.Tuple es) =
  failExpr
translateExpr (P.EChoose n _ e1 e2) =
  do (idsTrue,idsFalse) <- ask
     if n `S.member` idsTrue
       then
         translateExpr e1
       else if n `S.member` idsFalse
              then
                translateExpr e2
              else
                EIf  <$> mkChoice' n <*> local (const (S.insert n idsTrue, idsFalse)) (translateExpr e1)
                                     <*> local (const (idsTrue, S.insert n idsFalse)) (translateExpr e2)
translateCall :: P.Fun l -> [Expr] -> M Expr
translateCall (P.FunId f)           es = translateCall' f es
translateCall (P.FChoose n msg f1 f2) es =
  do let a = length es
     let args = [P.Var ('x' : show i) | i <- [0..a-1]]
     expr <- translateExpr (P.EChoose n msg (P.Call f1 args) (P.Call f2 args))
     s <- get
     let nd = length (_nondetFuns s)
     let def = FuncDef 
                { fName   = "nondetfun" ++ show nd
                , fParams = [('x' : show i, TStruct "MultiType") | i <- [0..a-1]]
                , fReturn = TStruct "MultiType"
                , fBody   = [SReturn expr]
                , fImplements = Nothing
                }
     put (s {_nondetFuns = def : _nondetFuns s })
     pure $ ECall ("nondetfun" ++ show nd) es

failExpr = pure (ECall "failure" [])


translateCall' "print" es'   = pure $ translatePrint es'
translateCall' "$$id$$" [e]  = pure e 
translateCall' "input" []    = pure $ ECall "input0" [] 
translateCall' "input" [e']  = pure $ ECall "input1" [e'] 
translateCall' "int"   [e']  = pure $ ECall "intMT" [e']
translateCall' "str"   [e']  = pure $ ECall "strMT" [e']
translateCall' f       es'
  = do let n = length es'
       s <- get
       put (s { _unknownFuns = S.insert (f, n) (_unknownFuns s) })
       pure (ECall (f ++ show n) es')

{-
  | n `elem` ["input", "int", "float", "str"]
  = error ("translateCall : unsupported arity: " ++ n ++ "/" ++ show (length es'))
  | otherwise               = translateCall (head (sortOn (editDistance n) ["input", "int", "float", "str","print"])) es'
-}


translateStmt :: P.Stmt l -> M Stmt
translateStmt (P.Block ss)  = SBlock <$> traverse translateStmt ss
translateStmt (x P.:= e)    = (\e' -> SExpr (ECall "assignMT" [EVar x, e'])) <$> translateExpr e
translateStmt (P.Expr e)    = SExpr <$> translateExpr e
translateStmt P.Pass        = pure $ SBlock []
translateStmt (P.AnnAssign _ _) = SExpr <$> failExpr
translateStmt (P.Conditional guards end) = do
  guards' <- traverse (\(e,s) -> (,) <$> translateExpr e <*> translateStmt s) guards
  end'    <- traverse translateStmt end
  let elseBlock = maybe [] (:[]) end'
  pure $ SBlock $ foldr (\(c,s) els -> [SIf c [s] els]) elseBlock guards'
translateStmt (P.While c body) =
  SWhile <$> translateExpr c <*> (pure <$> translateStmt body)
translateStmt P.Break    = pure SBreak
translateStmt P.Continue = pure SContinue
translateStmt (P.SChoose n _ s1 s2) =
  (\ c s1' s2' -> SIf c [s1'] [s2']) <$> mkChoice' n <*> translateStmt s1 <*> translateStmt s2


translatePrint :: [Expr] -> Expr
translatePrint es' = ECall "printvec" [EInt (length es'), EArray es']

--

generateChoiceFunction :: [(Int,Bool)] -> (Int,String) -> FuncDef
generateChoiceFunction fixedChoices i@(n,_)
  | Just b <- lookup n fixedChoices
  =
    FuncDef
      { fName   = choiceFun n
      , fParams = []
      , fReturn = TBit
      , fBody   = [SAssign (choiceVar i) (EInt (if b then 1 else 0)), SReturn (EVar (choiceVar i))]
      , fImplements = Nothing
      }
  | otherwise
  =
    FuncDef
      { fName   = choiceFun n
      , fParams = []
      , fReturn = TBit
      , fBody   = [SAssign (choiceVar i) (EHole Nothing), SReturn (EVar (choiceVar i))]
      , fImplements = Nothing
      }

generateResetChoices :: [(Int, String)] -> FuncDef
generateResetChoices l =
  FuncDef 
    { fName   = "resetChoices"
    , fParams = []
    , fReturn = TVoid
    , fBody   = SAssign "totalCost" (EInt 0):[SAssign (choiceVar i) (EInt 0)| i <- l]
    , fImplements = Nothing
    }

generateSetChoices :: [(Int,String)] -> FuncDef
generateSetChoices l =
  FuncDef 
    { fName   = "setChoices"
    , fParams = []
    , fReturn = TVoid
    , fBody   = [SExpr (ECall (choiceFun n) [])| i@(n,_) <- l]
    , fImplements = Nothing
    }

generateCalculateCosts :: [(Int,String)] -> FuncDef
generateCalculateCosts l =
  FuncDef 
    { fName   = "calculateCosts"
    , fParams = []
    , fReturn = TVoid
    , fBody   = [ SIf (EUnOp Not (EVar (choiceVar i))) 
                      [SAssign "totalCost" (EBinOp Add (EVar "totalCost") (EInt 1))] 
                      []
                | i@(_,name) <- l, head name /= '_']
    , fImplements = Nothing
    }


generateReferenceDriver :: FuncDef
generateReferenceDriver =
  FuncDef 
    { fName   = "reference_driver"
    , fParams = []
    , fReturn = TArray TChar (Just 100)
    , fBody   = [ SExpr (ECall "initializeOutput" [])
                , SExpr (ECall "reference" [])
                , SDecl (TArray TChar (Just 100)) "result" (Just (EVar "output"))
                , SExpr (ECall "resetChoices" [])
                , SReturn (EVar "result")
                ]
    , fImplements = Nothing
    }

{-
  minimize(totalCost);
}
-}

generateStudentDriver :: FuncDef
generateStudentDriver =
  FuncDef 
    { fName   = "student_driver"
    , fParams = []
    , fReturn = TArray TChar (Just 100)
    , fBody   = [ SExpr (ECall "initializeOutput" [])
                , SExpr (ECall "resetChoices" [])
                , SExpr (ECall "student" [])
                , SDecl (TArray TChar (Just 100)) "result" (Just (EVar "output"))
                , SExpr (ECall "setChoices" [])
                , SExpr (ECall "calculateCosts" [])
                , SMinimize (EVar "totalCost")
                , SExpr (ECall "resetChoices" [])
                , SReturn (EVar "result")
                ]
    , fImplements = Just "reference_driver"
    }

generateStudent :: S.Set P.VarId -> Stmt -> FuncDef
generateStudent vs s =
  FuncDef 
    { fName   = "student"
    , fParams = []
    , fReturn = TVoid
    , fBody   = [SDecl (TStruct "MultiType") x (Just none) | x <- S.toList vs] ++ [ s ]
    , fImplements = Nothing
    }
  where
    none = 
      ENew "MultiType" [ ("flag", EVar "NONE") ]

generateReference :: S.Set P.VarId -> Stmt -> FuncDef
generateReference vs s =
  FuncDef 
    { fName   = "reference"
    , fParams = []
    , fReturn = TVoid
    , fBody   = [SDecl (TStruct "MultiType") x Nothing | x <- S.toList vs] ++ [ s ]
    , fImplements = Nothing
    }

generateUnknownFunction :: (String, Int) -> FuncDef
generateUnknownFunction (f, n) =
  FuncDef 
    { fName   = f ++ show n
    , fParams = [('x' : show i, TStruct "MultiType") | i <- [0..n-1]]
    , fReturn = TStruct "MultiType"
    , fBody   = [SAssert (EBool False), SReturn $ ENew "MultiType" [ ("val", EInt 0) , ("flag", EVar "INTEGER") ] ]
    , fImplements = Nothing
    }

