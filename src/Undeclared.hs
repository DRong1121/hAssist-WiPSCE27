module Undeclared where

import AST
import Data.Set hiding (map)

usedVariables :: Expr -> Set VarId
usedVariables (Lit n)         = empty
usedVariables (SLit s)        = empty
usedVariables (Var v)         = singleton v
usedVariables (Add e1 e2)     = usedVariables e1 `union` usedVariables e2
usedVariables (Sub e1 e2)     = usedVariables e1 `union` usedVariables e2
usedVariables (Call f args)   = unions (map usedVariables args)
usedVariables (e1 :?: e2)     = usedVariables e1 `union` usedVariables e2

undeclaredVariables :: Stmt -> Set VarId
undeclaredVariables s = go s empty
  where
    go (Seq s1 s2)   us = go s1 (go s2 us)
    go (Print e)     us = us `union` usedVariables e
    go (x := e)      us = delete x (us `union` usedVariables e) 
    go (s1 :??: s2)  us = go s1 us `union` go s2 us
