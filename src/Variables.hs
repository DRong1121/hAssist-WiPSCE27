module Variables where

import AST
import Data.Set hiding (map)

variablesE :: Expr l -> Set VarId
variablesE (Lit n)         = empty
variablesE (FLit f)        = empty
variablesE (SLit s)        = empty
variablesE NoneLit         = empty
variablesE (Var v)         = singleton v
variablesE (Add e1 e2)     = variablesE e1 `union` variablesE e2
variablesE (Mul e1 e2)     = variablesE e1 `union` variablesE e2
variablesE (Sub e1 e2)     = variablesE e1 `union` variablesE e2
variablesE (Div e1 e2)     = variablesE e1 `union` variablesE e2
variablesE (FDiv e1 e2)    = variablesE e1 `union` variablesE e2
variablesE (Mod e1 e2)     = variablesE e1 `union` variablesE e2
variablesE (Exp e1 e2)     = variablesE e1 `union` variablesE e2
variablesE (Equ e1 e2)     = variablesE e1 `union` variablesE e2
variablesE (LessThan e1 e2)       = variablesE e1 `union` variablesE e2
variablesE (GreaterThan e1 e2)    = variablesE e1 `union` variablesE e2
variablesE (LessThanEquals e1 e2) = variablesE e1 `union` variablesE e2
variablesE (GreaterThanEquals e1 e2) = variablesE e1 `union` variablesE e2
variablesE (NotEquals e1 e2)      = variablesE e1 `union` variablesE e2
variablesE (Xor e1 e2)     = variablesE e1 `union` variablesE e2
variablesE (BAnd e1 e2)    = variablesE e1 `union` variablesE e2
variablesE (And e1 e2)     = variablesE e1 `union` variablesE e2
variablesE (Or e1 e2)      = variablesE e1 `union` variablesE e2
variablesE (Not e)         = variablesE e
variablesE (UMinus e)      = variablesE e
variablesE (UPlus e)       = variablesE e
variablesE (Call f args)   = unions (map variablesE args)
variablesE (Field e f)     = variablesE e
variablesE (Tuple es)      = unions (map variablesE es)
variablesE (EChoose _ _ e1 e2)     = variablesE e1 `union` variablesE e2

variablesS :: Stmt l -> Set VarId
variablesS s = go s 
  where
    go (Block ss)    = unions (map go ss)
    go (x := e)      = insert x (variablesE e) 
    go (Expr e)      = variablesE e
    go Pass          = empty
    go Break         = empty
    go Continue      = empty
    go (AnnAssign _ _) = empty
    go (Conditional guards end) = unions (map (\(e,s) -> variablesE e `union` go s) guards)
                                  `union` maybe empty go end
    go (While c body)   = variablesE c `union` go body
    go (SChoose _ _ s1 s2)  = go s1 `union` go s2
