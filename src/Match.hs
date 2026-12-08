{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE FunctionalDependencies #-}
module Match where

import AST
import Debug.Trace

-- Matcher a r x
--   a : what the match exposes
--   r : result
--   x : what to match on
type Matcher a r x = (a -> r) -> r -> x -> r

mmap :: (a -> b) -> Matcher a r x -> Matcher b r x
mmap h m s f x = m (s . h) f x

(&&&) :: (a -> Bool) -> (a -> Bool) -> (a -> Bool)
p1 &&& p2   =  \x -> p1 x && p2 x

(<|) :: Matcher a r x -> (a -> Bool) -> Matcher a r x
(m <| p) s f a  =  m (\r -> if p r then s r else f) f a

(<||) :: Monad m => Matcher a (m r) x -> (a -> m Bool) -> Matcher a (m r) x
(m <|| p) s f a  =  m (\r -> do b <- p r ; if b then s r else f) f a

_lit :: Choice l r => Matcher a r Int -> Matcher a r (Expr l)
_lit mI s f (Lit x)               =  mI s f x
_lit mI s f (EChoose n msg e1 e2) =  which (_lit mI) s f n msg e1 e2
_lit mI s f e                     =  f

_anySLit :: Eq l => Matcher (Expr l) r (Expr l)
_anySLit s f e@(SLit x)               =  s e
_anySLit s f (EChoose n msg e1 e2)    =
  _anySLit (\e1' -> _anySLit (\e2' -> s (choose n msg e1 e2)) (s e1) e2)
           (_anySLit s f e2)
           e1
_anySLit s f e                        =  f

_anyArithExpr :: Choice l r => Matcher (Expr l) r (Expr l)
_anyArithExpr s f e@(Lit _)          =  s e
_anyArithExpr s f e@(FLit _)         =  s e
_anyArithExpr s f e@(Var _)          =  s e
_anyArithExpr s f e@(Add e1 e2)      =  _anyArithExpr (\e1' -> _anyArithExpr (\e2' -> s (Add e1' e2')) f e2) f e1
_anyArithExpr s f e@(Mul e1 e2)      =  _anyArithExpr (\e1' -> _anyArithExpr (\e2' -> s (Mul e1' e2')) f e2) f e1
_anyArithExpr s f e@(Sub e1 e2)      =  _anyArithExpr (\e1' -> _anyArithExpr (\e2' -> s (Sub e1' e2')) f e2) f e1
_anyArithExpr s f e@(FDiv e1 e2)     =  _anyArithExpr (\e1' -> _anyArithExpr (\e2' -> s (FDiv e1' e2')) f e2) f e1
_anyArithExpr s f e@(Mod e1 e2)      =  _anyArithExpr (\e1' -> _anyArithExpr (\e2' -> s (Mod e1' e2')) f e2) f e1
_anyArithExpr s f e@(Div e1 e2)      =  _anyArithExpr (\e1' -> _anyArithExpr (\e2' -> s (Div e1' e2')) f e2) f e1
_anyArithExpr s f e@(Exp e1 e2)      =  _anyArithExpr (\e1' -> _anyArithExpr (\e2' -> s (Exp e1' e2')) f e2) f e1
_anyArithExpr s f e@(Xor e1 e2)      =  _anyArithExpr (\e1' -> _anyArithExpr (\e2' -> s (Xor e1' e2')) f e2) f e1
_anyArithExpr s f e@(BAnd e1 e2)     =  _anyArithExpr (\e1' -> _anyArithExpr (\e2' -> s (BAnd e1' e2')) f e2) f e1
_anyArithExpr s f e@(Call (FunId "int") [e1])   =  _anyArithExpr (\e1' -> s (Call (FunId "int") [e1'])) f e1
_anyArithExpr s f e@(Call (FunId "float") [e1]) =  _anyArithExpr (\e1' -> s (Call (FunId "float") [e1'])) f e1
_anyArithExpr s f (EChoose n msg e1 e2)          =  which _anyArithExpr s f n msg e1 e2
_anyArithExpr s f _                              =  f

_anyLogicalExpr :: Choice l r => Matcher (Expr l) r (Expr l)
_anyLogicalExpr s f e@(Equ _ _)               = s e
_anyLogicalExpr s f e@(LessThan _ _)          = s e
_anyLogicalExpr s f e@(GreaterThan _ _)       = s e
_anyLogicalExpr s f e@(GreaterThanEquals _ _) = s e
_anyLogicalExpr s f e@(LessThanEquals _ _)    = s e
_anyLogicalExpr s f e@(NotEquals _ _)         = s e
_anyLogicalExpr s f e@(And _ _)               = s e
_anyLogicalExpr s f e@(Or _ _)                = s e
_anyLogicalExpr s f e@(Not _)                 = s e
_anyLogicalExpr s f (EChoose n msg e1 e2)     =  which _anyLogicalExpr s f n msg e1 e2
_anyLogicalExpr s f _                         =  f

containsString :: String -> Expr l -> Bool
containsString s = go
  where
    go (SLit t)             =  s == t
    go (EChoose _ _ e1 e2)  =  go e1 || go e2
    go _                    =  False

_slit :: Choice l r => Matcher a r String -> Matcher a r (Expr l)
_slit mS s f (SLit x)               =  mS s f x
_slit mS s f (EChoose n msg e1 e2)  =  which (_slit mS) s f n msg e1 e2
_slit mS s f e                      =  f

_var :: (Show l, Choice l r) => Matcher a r String -> Matcher a r (Expr l)
_var mN s f (Var x)                =  mN s f x
_var mN s f (EChoose n msg e1 e2)  =  which (_var mN) s f n msg e1 e2
_var mN s f e                      =  f 

_funId :: Choice l r => Matcher a r String -> Matcher a r (Fun l)
_funId mN s f (FunId n)              = mN s f n
_funId mN s f (FChoose n msg f1 f2)  = which (_funId mN) s f n msg f1 f2

_funAri :: Choice l r => Matcher a r (String, Int) -> Matcher a r (Fun l, Int)
_funAri mT s f (FunId g, a)              =   mT s f (g, a)
_funAri mT s f (FChoose n msg g1 g2, a)  =   which (\s' f' g -> _funAri mT s' f' (g,a)) s f n msg g1 g2

_call0 :: Choice l r => Matcher a r String -> Matcher a r (Expr l)
_call0 mN s f (Call n [])            =  _funId mN s f n
_call0 mN s f (EChoose n msg e1 e2)  =  which (_call0 mN) s f n msg e1 e2
_call0 mN s f e                      =  f

_call1 :: Choice l r => Matcher a r String -> Matcher b r (Expr l) -> Matcher (a,b) r (Expr l)
_call1 mN mE s f (Call n [e])           =  _funId mN (\rn -> mE (\re -> s (rn,re)) f e) f n
_call1 mN mE s f (EChoose n msg e1 e2)  =  which (_call1 mN mE) s f n msg e1 e2
_call1 mN mE s f e                      =  f

_call :: Choice l r => Matcher a r (String, Int) -> Matcher b r [Expr l] -> Matcher (a,b) r (Expr l)
_call mN mEs s f (Call n es)            =  _funAri mN (\rn -> mEs (\res -> s (rn,res)) f es) f (n, length es)
_call mN mEs s f (EChoose n msg e1 e2)  =  which (_call mN mEs) s f n msg e1 e2
_call mN mEs s f e                      =  f

_list :: [Matcher a r (Expr l)] -> Matcher [a] r [Expr l]
_list []      s f []           = s []
_list []      s f (_:_)        = f
_list (_:_)   s f []           = f
_list (mE:mL) s f (e:l)        = mE (\re -> _list mL (\rl -> s (re:rl)) f l) f e

_tuple :: Choice l r => Matcher a r [Expr l] -> Matcher a r (Expr l)
_tuple mEs s f (Tuple es)             =  mEs s f es
_tuple mEs s f (EChoose n msg e1 e2)  =  which (_tuple mEs) s f n msg e1 e2
_tuple mEs s f e                      =  f

_cons :: Matcher a r x -> Matcher b r [x] -> Matcher (a,b) r [x]
_cons mH mT s f (x:xs)  = mH (\rh -> mT (\rt -> s (rh, rt)) f xs) f x
_cons mH mT s f []      = f

_snoc :: Matcher a r [x] -> Matcher b r x -> Matcher (a,b) r [x]
_snoc mI mL s f []      = f
_snoc mI mL s f xs      = mI (\ri -> mL (\rl -> s (ri, rl)) f (last xs)) f (init xs)

_firstOf :: Matcher b r a -> Matcher (b, a -> [a]) r [a]
_firstOf mE s f (x:xs)  = mE (\y -> s (y,(:xs)))
                             (_firstOf mE (\(y,f) -> s (y , (x :) . f)) f xs)  x
_firstOf mE s f []      = f

_callList :: Choice l r => Matcher a r (String, Int) -> [Matcher b r (Expr l)] -> Matcher (a,[b]) r (Expr l)
_callList mN mL = _call mN (_list mL)

_equ :: Choice l r => Matcher a r (Expr l) -> Matcher b r (Expr l) -> Matcher (a,b) r (Expr l)
_equ mE1 mE2 s f (Equ e1 e2)            =  mE1 (\r1 -> mE2 (\r2 -> s (r1,r2)) f e2) f e1
_equ mE1 mE2 s f (EChoose n msg e1 e2)  =  which (_equ mE1 mE2) s f n msg e1 e2
_equ mE1 mE2 s f e                      =  f

_add :: Choice l r => Matcher a r (Expr l) -> Matcher b r (Expr l) -> Matcher (a,b) r (Expr l)
_add mE1 mE2 s f (Add e1 e2)            =  mE1 (\r1 -> mE2 (\r2 -> s (r1,r2)) f e2) f e1
_add mE1 mE2 s f (EChoose n msg e1 e2)  =  which (_add mE1 mE2) s f n msg e1 e2
_add mE1 mE2 s f e                      =  f

_mul :: Choice l r => Matcher a r (Expr l) -> Matcher b r (Expr l) -> Matcher (a,b) r (Expr l)
_mul mE1 mE2 s f (Mul e1 e2)            =  mE1 (\r1 -> mE2 (\r2 -> s (r1,r2)) f e2) f e1
_mul mE1 mE2 s f (EChoose n msg e1 e2)  =  which (_mul mE1 mE2) s f n msg e1 e2
_mul mE1 mE2 s f e                      =  f

_div :: Choice l r => Matcher a r (Expr l) -> Matcher b r (Expr l) -> Matcher (a,b) r (Expr l)
_div mE1 mE2 s f (Div e1 e2)            =  mE1 (\r1 -> mE2 (\r2 -> s (r1,r2)) f e2) f e1
_div mE1 mE2 s f (EChoose n msg e1 e2)  =  which (_div mE1 mE2) s f n msg e1 e2
_div mE1 mE2 s f e                      =  f

_sub :: Choice l r => Matcher a r (Expr l) -> Matcher b r (Expr l) -> Matcher (a,b) r (Expr l)
_sub mE1 mE2 s f (Sub e1 e2)            =  mE1 (\r1 -> mE2 (\r2 -> s (r1,r2)) f e2) f e1
_sub mE1 mE2 s f (EChoose n msg e1 e2)  =  which (_sub mE1 mE2) s f n msg e1 e2
_sub mE1 mE2 s f e                      =  f

_fdiv :: Choice l r => Matcher a r (Expr l) -> Matcher b r (Expr l) -> Matcher (a,b) r (Expr l)
_fdiv mE1 mE2 s f (FDiv e1 e2)           =  mE1 (\r1 -> mE2 (\r2 -> s (r1,r2)) f e2) f e1
_fdiv mE1 mE2 s f (EChoose n msg e1 e2)  =  which (_fdiv mE1 mE2) s f n msg e1 e2
_fdiv mE1 mE2 s f e                      =  f

_mod :: Choice l r => Matcher a r (Expr l) -> Matcher b r (Expr l) -> Matcher (a,b) r (Expr l)
_mod mE1 mE2 s f (Mod e1 e2)            =  mE1 (\r1 -> mE2 (\r2 -> s (r1,r2)) f e2) f e1
_mod mE1 mE2 s f (EChoose n msg e1 e2)  =  which (_mod mE1 mE2) s f n msg e1 e2
_mod mE1 mE2 s f e                      =  f

_exp :: Choice l r => Matcher a r (Expr l) -> Matcher b r (Expr l) -> Matcher (a,b) r (Expr l)
_exp mE1 mE2 s f (Exp e1 e2)            =  mE1 (\r1 -> mE2 (\r2 -> s (r1,r2)) f e2) f e1
_exp mE1 mE2 s f (EChoose n msg e1 e2)  =  which (_exp mE1 mE2) s f n msg e1 e2
_exp mE1 mE2 s f e                      =  f

_xor :: Choice l r => Matcher a r (Expr l) -> Matcher b r (Expr l) -> Matcher (a,b) r (Expr l)
_xor mE1 mE2 s f (Xor e1 e2)            =  mE1 (\r1 -> mE2 (\r2 -> s (r1,r2)) f e2) f e1
_xor mE1 mE2 s f (EChoose n msg e1 e2)  =  which (_xor mE1 mE2) s f n msg e1 e2
_xor mE1 mE2 s f e                      =  f

_band :: Choice l r => Matcher a r (Expr l) -> Matcher b r (Expr l) -> Matcher (a,b) r (Expr l)
_band mE1 mE2 s f (BAnd e1 e2)           =  mE1 (\r1 -> mE2 (\r2 -> s (r1,r2)) f e2) f e1
_band mE1 mE2 s f (EChoose n msg e1 e2)  =  which (_band mE1 mE2) s f n msg e1 e2
_band mE1 mE2 s f e                      =  f

_and :: Choice l r => Matcher a r (Expr l) -> Matcher b r (Expr l) -> Matcher (a,b) r (Expr l)
_and mE1 mE2 s f (And e1 e2)            =  mE1 (\r1 -> mE2 (\r2 -> s (r1,r2)) f e2) f e1
_and mE1 mE2 s f (EChoose n msg e1 e2)  =  which (_and mE1 mE2) s f n msg e1 e2
_and mE1 mE2 s f e                      =  f

_or :: Choice l r => Matcher a r (Expr l) -> Matcher b r (Expr l) -> Matcher (a,b) r (Expr l)
_or mE1 mE2 s f (Or e1 e2)              =  mE1 (\r1 -> mE2 (\r2 -> s (r1,r2)) f e2) f e1
_or mE1 mE2 s f (EChoose n msg e1 e2)   =  which (_or mE1 mE2) s f n msg e1 e2
_or mE1 mE2 s f e                       =  f

_lessThan :: Choice l r => Matcher a r (Expr l) -> Matcher b r (Expr l) -> Matcher (a,b) r (Expr l)
_lessThan mE1 mE2 s f (LessThan e1 e2)      =  mE1 (\r1 -> mE2 (\r2 -> s (r1,r2)) f e2) f e1
_lessThan mE1 mE2 s f (EChoose n msg e1 e2) =  which (_lessThan mE1 mE2) s f n msg e1 e2
_lessThan mE1 mE2 s f e                     =  f

_greaterThan :: Choice l r => Matcher a r (Expr l) -> Matcher b r (Expr l) -> Matcher (a,b) r (Expr l)
_greaterThan mE1 mE2 s f (GreaterThan e1 e2)     =  mE1 (\r1 -> mE2 (\r2 -> s (r1,r2)) f e2) f e1
_greaterThan mE1 mE2 s f (EChoose n msg e1 e2)   =  which (_greaterThan mE1 mE2) s f n msg e1 e2
_greaterThan mE1 mE2 s f e                        =  f

_greaterThanEquals :: Choice l r => Matcher a r (Expr l) -> Matcher b r (Expr l) -> Matcher (a,b) r (Expr l)
_greaterThanEquals mE1 mE2 s f (GreaterThanEquals e1 e2) =  mE1 (\r1 -> mE2 (\r2 -> s (r1,r2)) f e2) f e1
_greaterThanEquals mE1 mE2 s f (EChoose n msg e1 e2)     =  which (_greaterThanEquals mE1 mE2) s f n msg e1 e2
_greaterThanEquals mE1 mE2 s f e                          =  f

_lessThanEquals :: Choice l r => Matcher a r (Expr l) -> Matcher b r (Expr l) -> Matcher (a,b) r (Expr l)
_lessThanEquals mE1 mE2 s f (LessThanEquals e1 e2) =  mE1 (\r1 -> mE2 (\r2 -> s (r1,r2)) f e2) f e1
_lessThanEquals mE1 mE2 s f (EChoose n msg e1 e2)  =  which (_lessThanEquals mE1 mE2) s f n msg e1 e2
_lessThanEquals mE1 mE2 s f e                      =  f

_notEquals :: Choice l r => Matcher a r (Expr l) -> Matcher b r (Expr l) -> Matcher (a,b) r (Expr l)
_notEquals mE1 mE2 s f (NotEquals e1 e2)      =  mE1 (\r1 -> mE2 (\r2 -> s (r1,r2)) f e2) f e1
_notEquals mE1 mE2 s f (EChoose n msg e1 e2)  =  which (_notEquals mE1 mE2) s f n msg e1 e2
_notEquals mE1 mE2 s f e                      =  f

_field :: Choice l r => Matcher a r (Expr l) -> Matcher b r String -> Matcher (a,b) r (Expr l)
_field mE mF s f (Field e field)        =  mE (\re -> mF (\rf -> s (re,rf)) f field) f e
_field mE mF s f (EChoose n msg e1 e2)  =  which (_field mE mF) s f n msg e1 e2
_field mE mF s f e                      =  f

_print :: (Choice l r, Show l) => Matcher a r (Expr l) -> Matcher a r (Stmt l)
_print mE s f = _expr (_call1 (_eq "print") mE) (s . snd) f

_assign :: Choice l r => Matcher a r String -> Matcher b r (Expr l) -> Matcher (a,b) r (Stmt l)
_assign mN mE s f (x := e)               =  mN (\rn -> mE (\re -> s (rn,re)) f e)  f x
_assign mN mE s f (SChoose n msg s1 s2)  =  which (_assign mN mE) s f n msg s1 s2
_assign mN mE s f e                      =  f

_annAssign :: Choice l r => Matcher a r (Expr l) -> Matcher b r (Expr l) -> Matcher (a,b) r (Stmt l)
_annAssign mE1 mE2 s f (AnnAssign e1 e2)            =  mE1 (\rn -> mE2 (\re -> s (rn,re)) f e2)  f e1
_annAssign mE1 mE2 s f (SChoose n msg s1 s2)        =  which (_annAssign mE1 mE2) s f n msg s1 s2
_annAssign mE1 mE2 s f e                            =  f

_expr :: (Choice l r, Show l) => Matcher a r (Expr l) -> Matcher a r (Stmt l)
_expr mE s f (Expr e)               =  mE s f e
_expr mE s f (SChoose n msg s1 s2)  =  which (_expr mE) s f n msg s1 s2
_expr mE s f e                      =  f

_stmtSeq :: Choice l r => Matcher a r (Stmt l) -> Matcher b r (Stmt l) -> Matcher ([Stmt l], a, b, [Stmt l]) r (Stmt l)
_stmtSeq mS1 mS2 s f (Block stmts) = go [] stmts
  where
    go pre (st1:st2:rest) =
      mS1 (\r1 -> mS2 (\r2 -> s (reverse pre, r1, r2, rest))
                       (go (st1:pre) (st2:rest)) st2)
          (go (st1:pre) (st2:rest)) st1
    go pre (st:rest) = go (st:pre) rest
    go _ [] = f
_stmtSeq mS1 mS2 s f (SChoose n msg s1 s2) = which (_stmtSeq mS1 mS2) s f n msg s1 s2
_stmtSeq mS1 mS2 s f _ = f

_lastStmt :: Choice l r => Matcher a r (Stmt l) -> Matcher ([Stmt l],a) r (Stmt l)
_lastStmt mS s f (Block stmts) = go [] stmts
  where
    go prefix [st] = mS (\r -> s (prefix, r)) f st
    go prefix (st:rest) = go (prefix ++ [st]) rest
    go _ [] = f
_lastStmt mS s f (SChoose n msg s1 s2) = which (_lastStmt mS) s f n msg s1 s2
_lastStmt mS s f _ = f

_singleIf :: Choice l r => Matcher a r (Expr l) -> Matcher b r (Stmt l) -> Matcher (a,b) r (Stmt l)
_singleIf mE mS s f (Conditional [(cond, body)] Nothing) =
  mE (\rc -> mS (\rb -> s (rc, rb)) f body) f cond
_singleIf mE mS s f (SChoose n msg s1 s2) = which (_singleIf mE mS) s f n msg s1 s2
_singleIf mE mS s f _ = f

_ifElse :: Choice l r => Matcher a r (Expr l) -> Matcher b r (Stmt l) -> Matcher c r (Stmt l) -> Matcher (a,b,c) r (Stmt l)
_ifElse mE mS1 mS2 s f (Conditional [(cond, ifBody)] (Just elseBody)) =
  mE (\rc -> mS1 (\rb1 -> mS2 (\rb2 -> s (rc, rb1, rb2)) f elseBody) f ifBody) f cond
_ifElse mE mS1 mS2 s f (SChoose n msg s1 s2) = which (_ifElse mE mS1 mS2) s f n msg s1 s2
_ifElse mE mS1 mS2 s f _ = f

_while :: Choice l r => Matcher a r (Expr l) -> Matcher b r (Stmt l) -> Matcher (a,b) r (Stmt l)
_while mC mB s f (While c body)          = mC (\rc -> mB (\rb -> s (rc, rb)) f body) f c
_while mC mB s f (SChoose n msg s1 s2)   = which (_while mC mB) s f n msg s1 s2
_while mC mB s f _                        = f

_conditional :: Choice l r => Matcher ([(Expr l, Stmt l)], Maybe (Stmt l)) r (Stmt l)
_conditional s f (Conditional guards elseBody) = s (guards, elseBody)
_conditional s f (SChoose n msg s1 s2) = which _conditional s f n msg s1 s2
_conditional s f _ = f

_conditionalElseLogical :: Choice l r => Matcher ([(Expr l, Stmt l)], Expr l, [Stmt l]) r (Stmt l)
_conditionalElseLogical s f (Conditional guards (Just (Expr cond))) =
  _anyLogicalExpr (\cond' -> s (guards, cond', [])) f cond
_conditionalElseLogical s f (Conditional guards (Just (Block (Expr cond : rest)))) =
  _anyLogicalExpr (\cond' -> s (guards, cond', rest)) f cond
_conditionalElseLogical s f (SChoose n msg s1 s2) = which _conditionalElseLogical s f n msg s1 s2
_conditionalElseLogical s f _ = f



_either :: Matcher a r x -> Matcher a r x -> Matcher a r x
_either m1 m2 s f x = m1 s (m2 s f x) x

_any :: Matcher a r a
_any s f x = s x

_is :: (a -> Bool) -> Matcher a r a
_is p s f y
  | p y        = s y
  | otherwise  = f

_eq :: Eq a => a -> Matcher a r a
_eq x s f y
  | x == y    = s y
  | otherwise = f

_neq :: Eq a => a -> Matcher a r a
_neq x s f y
  | x /= y    = s y
  | otherwise = f


which :: Choice l r => Matcher a r x -> (a -> r) -> r -> Int -> l -> x -> x -> r
which m s f n msg x y =
  m (\rx -> m (\ry -> choose n msg (s rx) (s ry)) (s rx) y)
    (m s f y)
    x
