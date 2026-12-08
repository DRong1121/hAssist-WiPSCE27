{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE TypeSynonymInstances #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE FunctionalDependencies #-}

module Rewrite where

import AST
import Match
import Variables
import Data.Array
import qualified Data.Set as S
import Data.List (sortOn, delete)
import Data.Foldable (foldrM)
import Data.Char (toLower, toUpper)
import Text.Read (readMaybe)

import Prelude hiding (log)

import Control.Monad (filterM)
import Control.Monad.State
import Debug.Trace
import Data.Yaml (decodeFileEither, FromJSON(..), withObject, (.:), (.:?), Value(..), Parser)
import qualified Data.Text as T

-- * Rewriting Monad * --

data RWState = RWState { rw_next_choice :: Int, rw_choices :: [(Int, String)], rw_variables_in_scope :: S.Set VarId }

type RW = StateT RWState IO

runRW :: RW a -> IO (a, [(Int, String)])
runRW p = do  (x, RWState _ l _) <- runStateT p (RWState 0 [] S.empty)
              pure (x, l)

-- ** Logging ** --

log :: String -> RW ()
log _ = pure ()
{-
log msg = lift (
            do putStrLn "#------------------------------------------------------------------------------#"
               putStrLn msg
          )
-}

data Label a b = a :@ b

-- ** Choice Generation ** --

instance Choice RuleName a => Choice RuleName (RW a) where
  choose n msg x y = choose n msg <$> x <*> y

mchoose :: Choice RuleName a => RuleName -> a -> a -> RW a
mchoose msg x y =
  do (RWState n l vs) <- get
     put (RWState (n+1) ((n, ruleNameStr msg) : l) vs)
     pure (choose n msg x y)

-- ** Variable recording

def :: VarId -> RW ()
def x = 
  do (RWState n l vs) <- get
     put (RWState n l (S.insert x vs))

isDef :: VarId -> RW Bool
isDef x = 
  do  RWState _ _ vs <- get
      pure (S.member x vs)

_undef :: Matcher VarId (RW a) VarId
_undef s f x = do b <- isDef x
                  if b then f
                       else s x

_def :: Matcher VarId (RW a) VarId
_def s f x = do b <- isDef x
                if b then s x
                     else f

-- * Rewrite Rule Infrastructure * --

-- ** Default Deterministic Rewrite ** --
--  Leaves the original expression as an option

(|>) :: (Choice RuleName b, Show b) => Matcher a (RW b) b -> (a -> Label b RuleName) -> (b -> RW b)
(m |> s) x = m (\ y -> let (x' :@ r) = s y
                       in do log (unlines [ruleNameStr r, show x, " ==> ", show x'])
                             mchoose r x x'
               ) (pure x) x

-- ** Committed Choice Rewrite
--  Removes the original expression as an option

(!>) :: (Choice RuleName b, Show b) => Matcher a (RW b) b -> (a -> Label b RuleName) -> (b -> RW b)
(m !> s) x = m (\ y -> let (x' :@ r) = s y
                       in do log (unlines [ruleNameStr r, show x, " ==> ", show x'])
                             pure x'
               ) (pure x) x

-- ** Nondeterministic Rewrite ** --
--  Rewrites to several possible alternatives

(|>>) :: (Choice RuleName b, Show b) => Matcher a (RW b) b -> (a -> RW (Label b RuleName)) -> (b -> RW b)
(m |>> s) x = m (\ y -> s y >>= \(x' :@ r) ->
                           do log (unlines [ruleNameStr r, show x, " ==> ", show x'])
                              mchoose r x x') (pure x) x


-- * Expression Rewrite Rules * --

type ERule = Expr RuleName -> RW (Expr RuleName)

 -- turn `input` into `input()`
ruleE2 :: ERule
ruleE2 = _var (_eq "input") |> \ _ -> inputCall :@ RuleE2

 -- turn `float(e)` into `int(e)`
ruleE3 :: ERule
ruleE3 = _call1 (_eq "float") _any |> \ (_,e) -> intCall e :@ RuleE3

-- x + y  >=>  x * y
-- ruleE4 :: ERule
-- ruleE4 = _add (_var _any) (_var _any) |> \ (x, y) -> Mul (Var x) (Var y) :@ RuleE4

-- turn `"unexpected string"` into `"expected string"`
ruleE6 :: [String] -> ERule
ruleE6 [] = error "ruleE6: empty list of expected strings"
ruleE6 l = 
  _slit (_any  <| (\ s -> l /= [s]))
  |>> \ (s :: String) -> (:@ RuleE6) <$> foldr1M (mchoose (RuleAux RuleE6)) (map SLit (delete s (take 3 (sortOn (editDistance s) l))))

foldr1M :: Monad m => (b -> b -> m b) -> [b] -> m b
foldr1M f (x:xs) = foldr (\x y -> y >>= f x) (pure x) xs

-- "xx" + e -> "xx " + e
ruleE6b :: String -> ERule
ruleE6b s = _add (_anySLit <| (containsString s &&& (not . containsString s'))) _any 
              |> \ (_, e) -> Add (SLit s') e 
              :@ RuleE6b
  where s' = s ++ " "

-- e + "xx" -> e
ruleE6c :: ERule
ruleE6c = _add _any _anySLit 
             |> \ (e, _) -> e 
             :@ RuleE6c

-- "xx" + var - > "xx" + str(var)
ruleE6d :: ERule
ruleE6d = _add _anySLit (_var _any) 
             |> \ (s, x) -> Add s (Call (FunId "str") [Var x]) 
             :@ RuleE6d

-- "xx" + (e1 * e2) -> "xx" + str(e1 * e2)
ruleE6e :: ERule
ruleE6e = _add _anySLit (_mul _any _any) 
             |> \ (s, (e1,e2)) -> Add s (Call (FunId "str") [Mul e1 e2])  
             :@ RuleE6e

-- e + "xx" -> e + " xx"
ruleE6f :: String -> ERule
ruleE6f s = _add _any (_anySLit <| (containsString s &&& (not . containsString s'))) 
              |> \ (e, _) -> Add e (SLit s') 
              :@ RuleE6f
  where s'=  ' ':s

-- "xx" + int(e) -> "xx" + str(e)
ruleE6g :: ERule
ruleE6g = _add _anySLit (_call1 (_eq "int") _any)
              |> \(s,(_,e)) -> Add s (Call (FunId "str") [e])
              :@ RuleE6g

-- x.y -> x*y
ruleE7 :: ERule
ruleE7 = _field (_var _any) _any |> \ (x,y) -> Mul (Var x) (Var y)  :@ RuleE7

-- f(e1, e2, ..., en) -> bf(e1, e2, ..., en) e.g. intput() -> input()
ruleE8 :: ERule
ruleE8 = _call (_is (`notElem` builtins)) _any 
            |>> \((f,_),es) ->
                (:@ RuleE8) <$> foldr1M (mchoose (RuleAux RuleE8)) 
                                     [Call (FunId f') es | f' <- take 2 (sortOn (editDistance f) builtinNames)]
            -- Call (FunId $ closestString builtinNames f) es :@ RuleE8
  where
    builtins = [("input",1),("input",0),("str",1),("float",1),("int",1),("print",1),("print",2),("print",3)]
    builtinNames = ["input","str","int","print"]

closestString :: [String] -> String -> String
closestString l s = head (sortOn (editDistance s) l)

-- int(print(e)) -> int(input(e))
ruleE9 :: ERule
ruleE9 = _call1 (_eq "int") (_call1 (_eq "print") _any) |> \ (_,(_,e)) -> intCall (input1Call e) :@ RuleE9

-- input(print(e)) -> input(e)
ruleE10 :: ERule
ruleE10 = _call1 (_eq "input") (_call1 (_eq "print") _any) |> \ (_,(_,e)) -> input1Call e :@ RuleE10

-- input() -> input("")
ruleE10b :: [String] -> ERule
ruleE10b [] = error "ruleE10b: empty list of expected strings"
ruleE10b l = _call0 (_eq "input") |>> \ _ -> (:@ RuleE10b) <$> ((\e -> Call (FunId "input") [e]) <$> foldr1M (mchoose (RuleAux RuleE10b)) (map SLit l))

-- input("wrong prompt") -> input("nearest expected prompt")
ruleE10c :: [String] -> ERule
ruleE10c [] = error "ruleE10c: empty list of expected strings"
ruleE10c l = _call1 (_eq "input") (_slit (_any <| (\ s -> notElem s l)))
               |>> \ (_, s) ->
                     (:@ RuleE10c) <$>
                     foldr1M (mchoose (RuleAux RuleE10c))
                             [Call (FunId "input") [SLit s'] | s' <- delete s (take 3 (sortOn (editDistance s) l))]

-- print("wrong string") -> print("nearest expected string")
ruleE10d :: [String] -> ERule
ruleE10d [] = error "ruleE10d: empty list of expected strings"
ruleE10d l = _call1 (_eq "print") (_slit (_any <| (\ s -> notElem s l)))
               |>> \ (_, s) ->
                     (:@ RuleE10d) <$>
                     foldr1M (mchoose (RuleAux RuleE10d))
                             [Call (FunId "print") [SLit s'] | s' <- delete s (take 3 (sortOn (editDistance s) l))]

-- str() -> int()
ruleE11 :: ERule
ruleE11 = _call1 (_eq "str") _any |> \(_,e) -> Call (FunId "int") [e] :@ RuleE11

-- ruleE13 :: ERule
-- ruleE13 = (_anyArithExpr <| (\ e -> wrong e && S.size (variablesE e) == 2))
--               |> \ e -> let [x , y]  =  S.toList (variablesE e)
--                         in  Mul (Var x) (Var y)
--               :@ RuleE13
--   where
--      wrong (Mul (Var _) (Var _))  =  False
--      wrong _                      =  True

-- print(<wrong_formula>) -> print(x*y) (for Assn.1 only)
ruleE13a :: ERule
ruleE13a = _call (_is (\(n,_) -> n == "print")) (_firstOf (_anyArithExpr <| (\ e -> wrong e && S.size (variablesE e) == 2)))
              |> \ (_,(e, mkList)) -> let [x , y]  =  S.toList (variablesE e)
                        in  Call (FunId "print") (mkList (Mul (Var x) (Var y)))
              :@ RuleE13a
  where
     wrong (Mul (Var _) (Var _))  =  False
     wrong _                      =  True

-- str(<wrong_formula>) -> str(x*y) (for Assn.1 only)
ruleE13b :: ERule
ruleE13b = _call1 (_eq "str") (_anyArithExpr <| (\ e -> wrong e && S.size (variablesE e) == 2))
              |> \ (_,e) -> let [x , y]  =  S.toList (variablesE e)
                        in  Call (FunId "str") [Mul (Var x) (Var y)]
              :@ RuleE13b
  where
     wrong (Mul (Var _) (Var _))  =  False
     wrong _                      =  True

--str(<wrong_formula>) -> str(10+x//2) (for Assn.3 only)
ruleE13c :: ERule
ruleE13c = _call1 (_eq "str") (_anyArithExpr <| (\ e -> wrong e && S.size (variablesE e) == 1))
               |> \ (_,e) -> let [x]  =  S.toList (variablesE e)
                             in  Call (FunId "str") [Add (Lit 10) (FDiv (Var x) (Lit 2))]
               :@ RuleE13c
  where
     wrong (Add (Lit 10) (FDiv (Var _) (Lit 2)))  =  False
     wrong (Add (FDiv (Var _) (Lit 2)) (Lit 10))  =  False
     wrong _                                      =  True

-- print(<wrong_formula>) -> print(10+x//2) (for Assn.3 only)
ruleE13d :: ERule
ruleE13d =
  _callList (_eq ("print", 3)) [_any, (_anyArithExpr <| (\ e -> wrong e && S.size (variablesE e) == 1)), _any]
            |> \ (_,[e1,e2,e3]) -> 
                  let [x]  =  S.toList (variablesE e2)
                  in  Call (FunId "print") [e1, Add (Lit 10) (FDiv (Var x) (Lit 2)), e3] 
            :@ RuleE13d
  where
     wrong (Add (Lit 10) (FDiv (Var _) (Lit 2)))  =  False
     wrong (Add (FDiv (Var _) (Lit 2)) (Lit 10))  =  False
     wrong _                                      =  True

-- str(<formula>) -> str(2*(x+y)) (for Assn.2 only)
ruleE13e :: ERule
ruleE13e = _call1 (_eq "str") (_anyArithExpr <| (\ e -> wrong e && S.size (variablesE e) == 2))
              |> \ (_,e) -> let [x , y]  =  S.toList (variablesE e)
                        in  Call (FunId "str") [Mul (Lit 2) (Add (Var x) (Var y))]
              :@ RuleE13e
  where
     wrong (Mul (Lit 2) (Add (Var _) (Var _)))  =  False
     wrong (Mul (Add (Var _) (Var _)) (Lit 2))  =  False
     wrong _                                    =  True

-- print(<wrong_formula>) -> print(<correct_formula>)
ruleE13f :: ERule
ruleE13f = _call (_is (\(n,_) -> n == "print")) (_firstOf (_anyArithExpr <| (\ e -> wrong e && S.size (variablesE e) == 2)))
              |> \ (_,(e, mkList)) -> let [x , y]  =  S.toList (variablesE e)
                        in  Call (FunId "print") (mkList (Mul (Lit 2) (Add (Var x) (Var y))))
              :@ RuleE13f
  where
     wrong (Mul (Lit 2) (Add (Var _) (Var _)))  =  False
     wrong (Mul (Add (Var _) (Var _)) (Lit 2))  =  False
     wrong _                                    =  True

-- (e,)  >=>  e
ruleE14 :: ERule
ruleE14 = _tuple (_list [_any]) 
            |> \[e] -> e
            :@ RuleE14

-- (n1,n2) >=>  n1.n2 (tuple -> float, Dutch error)
ruleE15 = _tuple (_list [_slit _any, _slit _any])
            |> \[n1,n2] -> FLit (read (show n1 ++ "." ++ show n2))
            :@ RuleE15

-- (print(es), e) -> print(es,e)
ruleE16 = _tuple (_list [mmap snd (_call (_is (\(n,_) -> n == "print")) _any), mmap pure _any])
             |> \[es1,es2] -> Call (FunId "print") (es1 ++ es2)
             :@ RuleE16

-- (...,...,...) -> print(...,...,...)
ruleE17 =
  _tuple _any
     |> \es -> Call (FunId "print") es
     :@ RuleE17

-- x' >=> x (undeclared var -> declared var)
ruleE18 = 
  _var _undef
    |>> \ x' -> 
    do  RWState _ _ vs <- get
        case map Var (take 3 (sortOn (editDistance x') (S.toList vs))) of
          [] -> (:@ RuleE18) <$> pure (Var x')
          l  -> (:@ RuleE18) <$> foldr1M (mchoose (RuleAux RuleE18)) l
                              
-- 'x' >=> x (str -> var)
ruleE19 =
  _slit _def
    |> \ x -> Var x
    :@ RuleE19

-- xy >=> x * y
ruleE20a =
  _var xy |> \(x,y) -> Mul (Var x) (Var y)
     :@ RuleE20a
  where
    xy s f w = do l <- filterM (\(x,y) -> (&&) <$> isDef x <*> isDef y) (splits w)
                  case l of
                    []        -> f
                    (x,y) : _ -> s (x,y)

    splits []      = []
    splits [_]     = [] 
    splits (x:xs)  = ([x],xs) : map (\(ys,zs) -> (x:ys,zs))  (splits' xs)
  
    splits' []      = []
    splits' [z]     = [([],[z])]
    splits' (x:xs)  = ([],(x:xs)) : map (\(ys,zs) -> (x:ys,zs))  (splits' xs)

-- axb >=> a * b
ruleE20b =
  _var axb |> \(a,b) -> Mul (Var a) (Var b)
     :@ RuleE20b
  where
    axb s f w = do l <- filterM (\(x,y) -> (&&) <$> isDef x <*> isDef y) (splits w)
                   case l of
                     []        -> f
                     (x,y) : _ -> s (x,y)

    splits []      = []
    splits [_]     = [] 
    splits (x:xs)  = ([x],xs) : map (\(ys,zs) -> (x:ys,zs))  (splits' xs)
  
    splits' []       = []
    splits' [_]      = []
    splits' ('x':zs) = [([],zs)]
    splits' (x:xs)   = map (\(ys,zs) -> (x:ys,zs))  (splits' xs)
     
-- a / b >=> a // b
ruleE21 :: ERule
ruleE21 =
  _div _any _any |> \(x,y) -> FDiv x y
     :@ RuleE21

-- a / b >=> a % b
ruleE21a :: ERule
ruleE21a =
  _div _any _any |> \(x,y) -> Mod x y
     :@ RuleE21a

ruleE21b :: ERule
ruleE21b =
  _fdiv _any _any |> \(x,y) -> Mod x y
     :@ RuleE21b

ruleE21c :: ERule
ruleE21c =
  _lessThanEquals _any _any |> \(x,y) -> Equ x y
     :@ RuleE21c

ruleE21d :: ERule
ruleE21d =
  _notEquals _any _any |> \(x,y) -> Equ x y
     :@ RuleE21d

ruleE21e :: ERule
ruleE21e =
  _lessThan _any _any |> \(x,y) -> GreaterThanEquals x y
     :@ RuleE21e

ruleE21f :: ERule
ruleE21f =
  _greaterThan _any _any |> \(x,y) -> GreaterThanEquals x y
     :@ RuleE21f

ruleE21g :: ERule
ruleE21g =
  _lessThanEquals _any _any |> \(x,y) -> GreaterThanEquals x y
     :@ RuleE21g

ruleE21h :: ERule
ruleE21h =
  _or _any _any |> \(x,y) -> And x y
     :@ RuleE21h

ruleE21i :: ERule
ruleE21i =
  _greaterThan _any _any |> \(x,y) -> LessThan x y
     :@ RuleE21i

ruleE21j :: ERule
ruleE21j =
  _lessThan _any _any |> \(x,y) -> GreaterThan x y
     :@ RuleE21j

ruleE21k :: ERule
ruleE21k =
  _greaterThanEquals _any _any |> \(x,y) -> GreaterThan x y
     :@ RuleE21k

ruleE21l :: ERule
ruleE21l =
  _lessThanEquals _any _any |> \(x,y) -> LessThan x y
     :@ RuleE21l

ruleE21m :: ERule
ruleE21m =
  _greaterThanEquals _any _any |> \(x,y) -> LessThanEquals x y
     :@ RuleE21m

ruleE21n :: ERule
ruleE21n =
  _lessThan _any _any |> \(x,y) -> LessThanEquals x y
     :@ RuleE21n

ruleE21o :: ERule
ruleE21o =
  _greaterThan _any _any |> \(x,y) -> LessThanEquals x y
     :@ RuleE21o

ruleE21p :: ERule
ruleE21p =
  _equ _any _any |> \(x,y) -> NotEquals x y
     :@ RuleE21p

-- e1 & e2  >=>  e1 and e2
ruleE21q :: ERule
ruleE21q =
  _band _any _any |> \(x,y) -> And x y
     :@ RuleE21q

-- input(input(e)) -> int(input(e))
ruleE22 :: ERule
ruleE22 = _call1 (_eq "input") (_call1 (_eq "input") _any)
             |> \ (_,(_,e)) -> intCall (input1Call e)  
             :@ RuleE22

-- input(input()) -> int(input())
ruleE22b :: ERule
ruleE22b = _call1 (_eq "input") (_call0 (_eq "input")) 
             |> \ (_,_) -> intCall inputCall
             :@ RuleE22b

-- input(int(e)) -> int(input(e))
ruleE23 :: ERule
ruleE23 = _call1 (_eq "input") (_call1 (_eq "int") _any) 
             |> \ (_,(_,e)) -> intCall (input1Call e)  
             :@ RuleE23

-- input(int()) -> int(input())
ruleE23b :: ERule
ruleE23b = _call1 (_eq "input") (_call0 (_eq "int")) 
             |> \ (_,_) -> intCall inputCall
             :@ RuleE23b

-- input(int) -> int(input())
ruleE23c :: ERule
ruleE23c = _call1 (_eq "input") (_var (_eq "int")) 
             |> \ (_,_) -> intCall inputCall
             :@ RuleE23c

-- int(str()) -> int(input())
ruleE23d :: ERule
ruleE23d = _call1 (_eq "int") (_call0 (_eq "str")) 
             |> \ (_,_) -> intCall inputCall
             :@ RuleE23d

-- str(print()) -> int(input())
ruleE23e :: ERule
ruleE23e = _call1 (_eq "str") (_call0 (_eq "print")) 
             |> \ (_,_) -> intCall inputCall
             :@ RuleE23e

-- print(e + print(e')) -> print(e, e')
ruleE24 :: ERule
ruleE24 = _call1 (_eq "print") (_add _any (_call1 (_eq "print") _any))
              |> \(_,(e1,(_,e2))) -> Call (FunId "print") [e1, e2]
              :@ RuleE24

-- print(e) + print(e') -> print(e, e')
ruleE25 :: ERule
ruleE25 = _add (_call1 (_eq "print") _any) (_call1 (_eq "print") _any)
              |> \((_,e1),(_,e2)) -> Call (FunId "print") [e1, e2]
              :@ RuleE25

-- "xx" * e -> "xx" + e
ruleE26 :: ERule
ruleE26 = _mul (_slit _any) _any
            |> \(s, e) -> Add (SLit s) e
            :@ RuleE26

-- input(e) -> input()
ruleE27 :: ERule
ruleE27 = _call1 (_eq "input") _any
            |> \(_, _) -> inputCall
            :@ RuleE27

-- int(n) -> int(input())
ruleE27b :: ERule
ruleE27b = _call1 (_eq "int") (_lit _any)
            |> \(_, _) -> intCall inputCall
            :@ RuleE27b


-- e % 2 -> e % 2 == 0
ruleE28 :: ERule
ruleE28 = _mod _any (_lit (_eq 2))
            |> \(e, _) -> Equ (Mod e (Lit 2)) (Lit 0)
            :@ RuleE28

-- print(var, "...") -> print("...")
ruleE29 :: ERule
ruleE29 = _call (_is (\(n,_) -> n == "print")) (_list [_any <| isVar, _anySLit])
            |> \(_, [_, s]) -> Call (FunId "print") [s]
            :@ RuleE29
  where
    isVar (Var _) = True
    isVar _       = False

-- print(e, ...) -> print(...)
ruleE29b :: ERule
ruleE29b = _call (_is (\(n, a) -> n == "print" && a >= 2)) _any
             |> \(_, es) -> Call (FunId "print") [last es]
             :@ RuleE29b


-- print(x) -> print("x")  where x is undefined
ruleE30 :: ERule
ruleE30 = _call1 (_eq "print") (_var _undef)
            |> \ (_, x) -> Call (FunId "print") [SLit x]
            :@ RuleE30

-- O -> 0
ruleE31 :: ERule
ruleE31 = _var (_eq "O") |> \ _ -> Lit 0 :@ RuleE31

-- x > n  (n /= 0)  >=>  x > 0
ruleE32 :: ERule
ruleE32 =
  _greaterThan (_var _any) (_lit (_any <| (/= 0))) |> \(x, _) -> GreaterThan (Var x) (Lit 0)
     :@ RuleE32

-- x < n  (n /= 0)  >=>  x < 0
ruleE33 :: ERule
ruleE33 =
  _lessThan (_var _any) (_lit (_any <| (/= 0))) |> \(x, _) -> LessThan (Var x) (Lit 0)
     :@ RuleE33

-- x <= n  (n /= -1)  >=>  x <= -1
ruleE34 :: ERule
ruleE34 =
  _lessThanEquals (_var _any) (_lit (_any <| (/= (-1)))) |> \(x, _) -> LessThanEquals (Var x) (Lit (-1))
     :@ RuleE34

-- x <= n  (n /= 10)  >=>  x <= 10
ruleE34b :: ERule
ruleE34b =
  _lessThanEquals (_var _any) (_lit (_any <| (/= 10))) |> \(x, _) -> LessThanEquals (Var x) (Lit 10)
     :@ RuleE34b

-- x >= n  (n /= 1)  >=>  x >= 1
ruleE35 :: ERule
ruleE35 =
  _greaterThanEquals (_var _any) (_lit (_any <| (/= 1))) |> \(x, _) -> GreaterThanEquals (Var x) (Lit 1)
     :@ RuleE35

-- complex boolean condition on a single variable x  >=>  x > 0 | x < 0 | x == 0
-- fires when the condition is NOT already of the form  x OP n  (x a variable, n an integer literal)
ruleE36 :: ERule
ruleE36 = _any <| isTarget
             |>> \c ->
               let [x] = S.toList (variablesE c)
               in (:@ RuleE36) <$>
                    foldr1M (mchoose (RuleAux RuleE36))
                            [GreaterThan (Var x) (Lit 0), LessThan (Var x) (Lit 0), Equ (Var x) (Lit 0)]
  where
    isTarget c = S.size (variablesE c) == 1 && isBool c && notSimple c
    isBool (GreaterThan _ _)       = True
    isBool (LessThan _ _)          = True
    isBool (Equ _ _)               = True
    isBool (GreaterThanEquals _ _) = True
    isBool (LessThanEquals _ _)    = True
    isBool (NotEquals _ _)         = True
    isBool _                       = False
    notSimple (GreaterThan      (Var _) (Lit _)) = False
    notSimple (LessThan         (Var _) (Lit _)) = False
    notSimple (Equ              (Var _) (Lit _)) = False
    notSimple (GreaterThanEquals (Var _) (Lit _)) = False
    notSimple (LessThanEquals   (Var _) (Lit _)) = False
    notSimple _                                   = True

-- e1 == e2  >=>  e1 > e2
ruleE37 :: ERule
ruleE37 = _equ _any _any
             |> \ (e1, e2) -> GreaterThan e1 e2
              :@ RuleE37

-- "slit" + e -> e
ruleE38 :: ERule
ruleE38 = _add _anySLit _any
             |> \(_, e) -> e
             :@ RuleE38

-- print("slit", e1, ...) -> print(e1, ...)
ruleE38b :: ERule
ruleE38b = _call (_is (\(n, a) -> n == "print" && a > 1)) (_cons _anySLit _any)
             |> \(_, (_, rest)) -> Call (FunId "print") rest
             :@ RuleE38b

-- print(e1, ..., "slit") -> print(e1, ...)
ruleE38c :: ERule
ruleE38c = _call (_is (\(n, a) -> n == "print" && a > 1)) (_snoc _any _anySLit)
             |> \(_, (rest, _)) -> Call (FunId "print") rest
             :@ RuleE38c

-- print(int(e)) -> print(e)
ruleE38d :: ERule
ruleE38d = _call1 (_eq "print") (_call1 (_eq "int") _any)
             |> \(_, (_, e)) -> Call (FunId "print") [e]
             :@ RuleE38d

-- print(float(e)) -> print(e)
ruleE38e :: ERule
ruleE38e = _call1 (_eq "print") (_call1 (_eq "float") _any)
             |> \(_, (_, e)) -> Call (FunId "print") [e]
             :@ RuleE38e

-- x >= 25 -> x >= 5
ruleE39 :: ERule
ruleE39 = _greaterThanEquals (_var _any) (_lit (_eq 25))
            |> \(x, _) -> GreaterThanEquals (Var x) (Lit 5)
             :@ RuleE39

-- x >= 30 -> x >= 3
ruleE39b :: ERule
ruleE39b = _greaterThanEquals (_var _any) (_lit (_eq 30))
             |> \(x, _) -> GreaterThanEquals (Var x) (Lit 3)
              :@ RuleE39b

-- print() -> print("hittegolf")
ruleE39c :: ERule
ruleE39c = _call0 (_eq "print")
             |> \_ -> Call (FunId "print") [SLit "hittegolf"]
              :@ RuleE39c

-- warm >= n  (n /= 5)  >=>  warm >= 5
ruleE40 :: ERule
ruleE40 = _greaterThanEquals (_var (_eq "warm")) (_lit (_any <| (/= 5)))
             |> \(_, _) -> GreaterThanEquals (Var "warm") (Lit 5)
              :@ RuleE40

-- heet >= n  (n /= 3)  >=>  heet >= 3
ruleE41 :: ERule
ruleE41 = _greaterThanEquals (_var (_eq "heet")) (_lit (_any <| (/= 3)))
             |> \(_, _) -> GreaterThanEquals (Var "heet") (Lit 3)
              :@ RuleE41

applyEverywhereEE :: ERule -> Expr RuleName -> RW (Expr RuleName)
applyEverywhereEE r = go1
  where
    go1 (EChoose n msg e1 e2)  = EChoose n msg <$> go1 e1 <*> go1 e2
    go1 e            = go2 e >>= r

    go2 (Add e1 e2)  = Add   <$> go1 e1 <*> go1 e2
    go2 (Mul e1 e2)  = Mul   <$> go1 e1 <*> go1 e2
    go2 (Sub e1 e2)  = Sub   <$> go1 e1 <*> go1 e2
    go2 (Div e1 e2)  = Div   <$> go1 e1 <*> go1 e2
    go2 (FDiv e1 e2) = FDiv  <$> go1 e1 <*> go1 e2
    go2 (Mod e1 e2)  = Mod   <$> go1 e1 <*> go1 e2
    go2 (Exp e1 e2)  = Exp   <$> go1 e1 <*> go1 e2
    go2 (Equ e1 e2)  = Equ   <$> go1 e1 <*> go1 e2
    go2 (UPlus e)    = UPlus <$> go1 e
    go2 (Lit n)      = pure $ Lit n
    go2 (FLit f)     = pure $ FLit f
    go2 (SLit n)     = pure $ SLit n
    go2 (Var x)      = pure $ Var x
    go2 (Call f es)  = Call f <$> traverse go1 es
    go2 (Field e f)  = (\ e' -> Field e' f) <$>go1 e
    go2 (Tuple es)   = Tuple <$> traverse go1 es

applyEverywhereES :: ERule -> Stmt RuleName -> RW (Stmt RuleName)
applyEverywhereES r = schemeS pure r
{-
  where
    go (Block ss)    =  Block <$> traverse go ss
    go (x := e)      =  (x :=) <$> applyEverywhereEE r e
    go (Expr e)      =  Expr <$> applyEverywhereEE r e
    go Pass          =  pure Pass
    go (AnnAssign e1 e2) = AnnAssign <$> applyEverywhereEE r e1 <*> applyEverywhereEE r e2
    go (SChoose n msg s1 s2)  =  SChoose n msg <$> go s1 <*> go s2
-}

schemeS :: (Stmt RuleName -> RW (Stmt RuleName)) -> (Expr RuleName -> RW (Expr RuleName)) -> (Stmt RuleName -> RW (Stmt RuleName))
schemeS tS tE = goS
  where
    goS (SChoose n msg s1 s2)  =  SChoose n msg <$> goS s1 <*> goS s2
    goS s                      =  goS' s >>= tS

    goS' (Block ss)                =  Block <$> traverse goS ss
    goS' (x := e)                  =  (x :=) <$> goE e <* def x
    goS' (Expr e)                  =  Expr <$> goE e
    goS' Pass                      =  pure Pass
    goS' Break                     =  pure Break
    goS' Continue                  =  pure Continue
    goS' (Conditional guards end)   =  Conditional <$> traverse (\(e,s) -> (,) <$> goE e <*> goS s) guards <*> traverse goS end
    goS' (While c body)            =  While <$> goE c <*> goS body
    goS' (AnnAssign e1 e2)         =  AnnAssign <$> goE e1 <*> goE e2
    
    goE (EChoose n msg e1 e2)  = EChoose n msg <$> goE e1 <*> goE e2
    goE e                      = goE' e >>= tE

    goE' (Add e1 e2)  = Add   <$> goE e1 <*> goE e2
    goE' (Mul e1 e2)  = Mul   <$> goE e1 <*> goE e2
    goE' (Sub e1 e2)  = Sub   <$> goE e1 <*> goE e2
    goE' (Div e1 e2)  = Div   <$> goE e1 <*> goE e2
    goE' (FDiv e1 e2) = FDiv  <$> goE e1 <*> goE e2
    goE' (Mod e1 e2)  = Mod   <$> goE e1 <*> goE e2
    goE' (Exp e1 e2)  = Exp   <$> goE e1 <*> goE e2
    goE' (Equ e1 e2)  = Equ   <$> goE e1 <*> goE e2
    goE' (LessThan e1 e2) = LessThan <$> goE e1 <*> goE e2
    goE' (GreaterThan e1 e2) = GreaterThan <$> goE e1 <*> goE e2
    goE' (LessThanEquals e1 e2) = LessThanEquals <$> goE e1 <*> goE e2
    goE' (GreaterThanEquals e1 e2) = GreaterThanEquals <$> goE e1 <*> goE e2
    goE' (NotEquals e1 e2) = NotEquals <$> goE e1 <*> goE e2
    goE' (Xor e1 e2)  = Xor   <$> goE e1 <*> goE e2
    goE' (BAnd e1 e2) = BAnd  <$> goE e1 <*> goE e2
    goE' (And e1 e2)  = And   <$> goE e1 <*> goE e2
    goE' (Or e1 e2)   = Or    <$> goE e1 <*> goE e2
    goE' (Not e)      = Not   <$> goE e
    goE' (UPlus e)    = UPlus <$> goE e
    goE' (UMinus e)   = UMinus <$> goE e
    goE' (Lit n)      = pure $ Lit n
    goE' (FLit f)     = pure $ FLit f
    goE' (SLit n)     = pure $ SLit n
    goE' NoneLit      = pure NoneLit
    goE' (Var x)      = pure $ Var x
    goE' (Call f es)  = Call f <$> traverse goE es
    goE' (Field e f)  = (\ e' -> Field e' f) <$> goE e
    goE' (Tuple es)   = Tuple <$> traverse goE es

type SRule = Stmt RuleName -> RW (Stmt RuleName)

-- print = e -> print(e)
ruleS0 :: SRule
ruleS0 = _assign (_eq "print") _any
           |> \ (_,e) -> printStmt [e] :@ RuleS0

  -- turn `x = input()` into `x = int(input())`
ruleS2 :: SRule
ruleS2 = _assign _any (_call (_is ((== "input") . fst)) _any) |> \(x,(_,es)) -> x := intCall (Call (FunId "input") es) :@ RuleS2

 -- turn `print(x)` into `print("x")`
ruleS3 :: SRule
ruleS3 = _print (_var _any) |> \ x -> printStmt [SLit x] :@ RuleS3

-- print(x)  >=>  if x % 2 != 0: print(x)
ruleS55 :: SRule
ruleS55 = _print (_var _any)
             |> \ x -> Conditional [(NotEquals (Mod (Var x) (Lit 2)) (Lit 0), printStmt [Var x])] Nothing
              :@ RuleS55

-- print(s)  >=>  print(x)   where s is a string literal and x is any defined variable
ruleS58 :: SRule
ruleS58 = _print (_slit _any)
             |>> \ s ->
               do RWState _ _ vs <- get
                  case S.toList vs of
                    []  -> pure (printStmt [SLit s] :@ RuleS58)
                    xs  -> (:@ RuleS58) <$> foldr1M (mchoose (RuleAux RuleS58)) (map (\v -> printStmt [Var v]) xs)

-- print(var) -> print("xx", var)
ruleS4a :: String -> SRule
ruleS4a s = _print (_var _any) |> \ x -> printStmt [SLit s, Var x] :@ RuleS4a

-- print(x*y) -> print("xx", x*y)
ruleS4b :: String -> SRule
ruleS4b s = _print (_mul _any _any) |> \ (e1,e2) -> printStmt [SLit s, Mul e1 e2] :@ RuleS4b

-- print(var) -> print("xx", var, "yy")
ruleS4c :: String -> String -> SRule
ruleS4c s1 s2 = _print (_var _any) |> \ x -> printStmt [SLit s1, Var x, SLit s2] :@ RuleS4c

-- print(x+y) -> print("xx", x+y, "yy") 
ruleS4d :: String -> String -> SRule
ruleS4d s1 s2 = _print (_add _any _any) |> \ (e1,e2) -> printStmt [SLit s1, Add e1 e2, SLit s2] :@ RuleS4d

-- var = print(e) -> var = int(input(e))
ruleS5 :: SRule
ruleS5 = _assign _any (_call1 (_eq "print") _any) |> \(x,(_,e)) -> x := intCall (input1Call e) :@ RuleS5

-- print(e1) + e2 -> print(e1 + e2)
ruleS6a :: SRule
ruleS6a = _expr (_add (_call1 (_eq "print") _any) _any)
            |> \ ((_,e1),e2) -> printStmt [Add e1 e2]  :@ RuleS6a

-- print(e1 + print(e2)) -> print(e1 + e2)
ruleS6b :: SRule
ruleS6b = _print (_add _any (_call1 (_eq "print") _any))
            |> \ (e1,(_,e2)) -> printStmt [Add e1 e2]  :@ RuleS6b

-- var -> print("xx", var)
ruleS7a :: String -> SRule
ruleS7a s = _expr (_var _any)
             |> \ x -> printStmt [SLit s, Var x] :@ RuleS7a

-- e1*e2 -> print("xx", e1 * e2)
ruleS7b :: String -> SRule
ruleS7b s = _expr (_mul _any _any)
             |> \ (e1,e2) -> printStmt [SLit s, Mul e1 e2] :@ RuleS8

-- print(e1, e2, e3) -> print(e1, e2)
ruleS9 :: SRule
ruleS9 = _expr (_callList (_eq ("print", 3)) [_any, _any, _any])
            |> \ (_,[e1,e2,_]) -> printStmt [e1, e2] :@ RuleS9

-- print(e1, e2) -> print(e1, e2, string)
ruleS9b :: String -> SRule
ruleS9b s = _expr (_callList (_eq ("print", 2)) [_any, _any])
             |> \ (_,[e1,e2]) -> printStmt [e1, e2, SLit s] :@ RuleS9b

-- print(e) -> pass (drop print)
ruleS10 :: SRule
ruleS10 = _expr (_call1 (_eq "print") _any)
             |> \ _ -> Pass
             :@ RuleS10

-- var -> pass
ruleS10b :: SRule
ruleS10b = _expr (_var _any)
             |> \ _ -> Pass
             :@ RuleS10b

-- var = <wrong_formula> -> var = x*y (for Assn.1 only)
ruleS11 :: SRule
ruleS11 = _assign _any (_anyArithExpr <| (\ e -> wrong e && S.size (variablesE e) == 2))
              |> \ (v,e) -> let [x , y]  =  S.toList (variablesE e)
                        in  v := Mul (Var x) (Var y)
              :@ RuleS11
  where
     wrong (Mul (Var _) (Var _))  =  False
     wrong _                      =  True

-- var = <formula> -> var = x+y
ruleS11b :: SRule
ruleS11b = _assign _any (_anyArithExpr <| (\ e -> wrong e && S.size (variablesE e) == 2))
              |> \ (v,e) -> let [x , y]  =  S.toList (variablesE e)
                        in  v := Mul (Lit 2) (Add (Var x) (Var y))
              :@ RuleS11b
  where
     wrong (Mul (Lit 2) (Add (Var _) (Var _)))  =  False
     wrong (Mul (Add (Var _) (Var _)) (Lit 2))  =  False
     wrong _                                    =  True

-- var = <wrong_formula> -> var = 10+x//2 (for Assn.3 only)
ruleS11c :: SRule
ruleS11c = _assign _any (_anyArithExpr <| (\ e -> wrong e && S.size (variablesE e) == 1))
               |> \ (v,e) -> let [x]  =  S.toList (variablesE e)
                         in  v := Add (Lit 10) (FDiv (Var x) (Lit 2))
               :@ RuleS11c
  where
     wrong (Add (Lit 10) (FDiv (Var _) (Lit 2)))  =  False
     wrong (Add (FDiv (Var _) (Lit 2)) (Lit 10))  =  False
     wrong _                                      =  True

-- var = <wrong_formula> -> var = x+y//2 (for Assn.3 only)
ruleS11d :: SRule
ruleS11d = _assign _any (_anyArithExpr <| (\ e -> wrong e && S.size (variablesE e) == 2))
               |>> \ (v,e) -> let [x, y]  =  S.toList (variablesE e)
                             in (:@ RuleS11d) <$> (mchoose (RuleAux RuleS11d) 
                                  (v := Add (Var x) (FDiv (Var y) (Lit 2)))
                                  (v := Add (Var y) (FDiv (Var x) (Lit 2)))) 
               
  where
     wrong (Add (Var _) (FDiv (Var _) (Lit 2)))  =  False
     wrong (Add (FDiv (Var _) (Lit 2)) (Var _))  =  False
     wrong _                                      =  True

-- print:e -> print(e)
ruleS12 :: SRule
ruleS12 = _annAssign (_var (_eq "print")) _any
             |> \ (_,e) -> printStmt [e]
             :@ RuleS12

-- var:e -> var = e
ruleS13 :: SRule
ruleS13 = _annAssign (_var (_neq "print")) _any
             |> \ (x,e) -> x := e
             :@ RuleS13


  -- turn `x = n` into `x = int(input())`
ruleS14 :: SRule
ruleS14 = _assign _any (_lit _any) |> \(x,_) -> x := intCall inputCall :@ RuleS14

-- x = int(input(e))  >=>  x = 1
ruleS53 :: SRule
ruleS53 = _assign _any (_call1 (_eq "int") (_call1 (_eq "input") _any))
             |> \(x,_) -> x := Lit 1
             :@ RuleS53

-- x = int(input())  >=>  x = 1
ruleS61 :: SRule
ruleS61 = _assign _any (_call1 (_eq "int") (_call0 (_eq "input")))
             |> \(x,_) -> x := Lit 1
             :@ RuleS61

  -- turn `x == e` into `x = e`
ruleS15a :: SRule
ruleS15a = _expr (_equ (_var _any) _any) |> \(x,e) -> x := e :@ RuleS15a

  -- turn `e == x` into `x = e`
ruleS15b :: SRule
ruleS15b = _expr (_equ _any (_var _any)) |> \(e,x) -> x := e :@ RuleS15b

-- input(e1, e2, ...) -> print(e1, e2, ...)
ruleS16 :: SRule
ruleS16 = _expr (_call (_is (\(n,_) -> n == "input")) _any) 
             |> \(_,es) -> printStmt es
             :@ RuleS16

-- var=print(e) -> var=int(e)
ruleS17 :: SRule
ruleS17 = _assign _any (_call1 (_eq "print") _any)
             |> \(x,(_,e)) -> x := intCall e
             :@ RuleS17

-- print('xx') -> print('xx', var)
ruleS18 :: SRule
ruleS18 =
  _expr (_call1 (_eq "print") _anySLit)
    |>> \(_,se) ->
           do  RWState _ _ vs <- get
               case S.toList vs of
                 [] -> (:@ RuleE18) <$> pure Pass
                 l  -> (:@ RuleE18) <$> foldr1M (mchoose (RuleAux RuleE18)) 
                                            [printStmt  [se, Var x] | x <- l ]

-- input(var) -> var = int(input())
ruleS19 :: SRule
ruleS19 =
  _expr (_call1 (_eq "input") (_var _undef))
    |> \(_, x) -> x := intCall inputCall
    :@ RuleS19


block :: [Stmt RuleName] -> Stmt RuleName
block [s] = s
block ss  = Block ss

-- NestedIfToElif rule
ruleS20 :: SRule
ruleS20 = _singleIf _any (_lastStmt _conditional)
             |> \(cond,(prefix,(chain,end))) ->
                    let body = case prefix of
                                 []     -> Pass
                                 [st]   -> st
                                 stmts  -> Block stmts
                    in Conditional ((cond, body) : chain) end 
              :@ RuleS20

-- DetachedIfAfterElseRule
ruleS21 :: SRule
ruleS21 = _stmtSeq _conditional (_singleIf _any _any)
             |> \ (pre, (guards, elseBody), (cond, body), suf) ->
                    block (pre ++ [Conditional (guards ++ [(cond, body)]) elseBody] ++ suf)
              :@ RuleS21

-- ElseWithConditionRule
ruleS22 :: SRule
ruleS22 = _conditionalElseLogical
             |> \ (guards, cond, rest) ->
                    let body = case rest of
                                 []     -> Pass
                                 [st]   -> st
                                 stmts  -> Block stmts
                    in Conditional (guards ++ [(cond, body)]) Nothing
              :@ RuleS22

-- "..." -> print("...")
ruleS23 :: SRule
ruleS23 = _expr (_slit _any)
              |> \ s -> printStmt [SLit s]
              :@ RuleS23

-- if c:
--   s1
-- s2
-- ->
-- if c:
--   s1
-- else:
--   s2
ruleS24 :: SRule
ruleS24 = _stmtSeq (_singleIf _any _any) _any
             |> \ (pre, (cond, ifBody), elseBody, suf) ->
                    block (pre ++ [Conditional [(cond, ifBody)] (Just elseBody)] ++ suf)
              :@ RuleS24

-- if c:
--   s1
--   s2
-- if c:
--   s1
-- else:
--   s2
ruleS25 :: SRule
ruleS25 = _singleIf _any (_lastStmt _any)
             |> \ (cond, (prefix, lastStmt)) ->
                    let body = case prefix of
                                 []    -> Pass
                                 [st]  -> st
                                 stmts -> Block stmts
                    in Conditional [(cond, body)] (Just lastStmt)
              :@ RuleS25

-- if c:
--   s
--   x += n
-- >=>
-- if c:
--   s
-- x += n  [increment hoisted out of the if body]
ruleS54 :: SRule
ruleS54 = _singleIf _any
             (_lastStmt (_assign _any (_add (_var _any) (_lit _any)) <| \(x,(y,_)) -> x == y))
             |> \ (cond, (prefix, (x, (_, n)))) ->
                    let body = case prefix of
                                 []    -> Pass
                                 [st]  -> st
                                 stmts -> Block stmts
                    in Block [Conditional [(cond, body)] Nothing, x := Add (Var x) (Lit n)]
              :@ RuleS54

-- x += n; if c: s  >=>  if c: s; x += n   [increment and if swapped]
ruleS60 :: SRule
ruleS60 = _stmtSeq (_assign _any (_add (_var _any) (_lit _any)) <| \(x,(y,_)) -> x == y)
                   (_singleIf _any _any)
             |> \ (pre, (x, (_, n)), (cond, ifBody), suf) ->
                    block (pre ++ [Conditional [(cond, ifBody)] Nothing, x := Add (Var x) (Lit n)] ++ suf)
              :@ RuleS60

-- replace condition of if-then-else by x % 2 == 0
ruleS26 :: SRule
ruleS26 = (_conditional <| firstCondWrong)
             |> \ ((c, s) : rest, end) ->
                    let [x] = S.toList (variablesE c)
                    in  Conditional ((Equ (Mod (Var x) (Lit 2)) (Lit 0), s) : rest) end
              :@ RuleS26
  where
    firstCondWrong (((c, _) : _), _) = wrong c && S.size (variablesE c) == 1
    firstCondWrong _                  = False
    wrong (Equ (Mod (Var _) (Lit 2)) (Lit 0)) = False
    wrong _                                    = True

-- if c:
--   s1
-- elif c2:
--   s2
-- ->
-- if c:
--  s1
-- else:
--  s2
ruleS27 :: SRule
ruleS27 = (_conditional <| \ (guards, end) -> length guards == 2 && end == Nothing)
             |> \ (guards, _) ->
                    let [(c, s1), (_, s2)] = guards
                    in  Conditional [(c, s1)] (Just s2)
              :@ RuleS27


-- if c:
--   s1
-- ->
-- if c:
--   s1
-- else:
--   print("oneven")
ruleS28 :: SRule
ruleS28 = _singleIf _any _any
             |> \ (cond, ifBody) ->
                    Conditional [(cond, ifBody)] (Just (printStmt [SLit "oneven"]))
              :@ RuleS28

-- if c1:
--  s1
-- if c2:
--  s2 
-- ->
-- if c1:
--  s1
-- else:
--  c2
ruleS29 :: SRule
ruleS29 = _stmtSeq (_singleIf _any _any) (_singleIf _any _any)
             |> \ (pre, (cond1, ifBody1), (_, ifBody2), suf) ->
                    block (pre ++ [Conditional [(cond1, ifBody1)] (Just ifBody2)] ++ suf)
              :@ RuleS29

-- if c1:
--  s1
-- else:
--  if c2:
--   s2
-- ->
-- if c1:
--   s1
-- else:
--   s2
ruleS30 :: SRule
ruleS30 = _ifElse _any _any (_singleIf _any _any)
             |> \ (c1, s1, (_, s2)) ->
                    Conditional [(c1, s1)] (Just s2)
              :@ RuleS30

ruleS31 :: SRule
ruleS31 = _expr (_var _undef) |> \ x -> printStmt [SLit x] :@ RuleS31

-- if c1:
--   s1
-- if c2:     ← an if-elif?-else chain
--   s2
-- else:
--   s3
-- ->
-- if c1:
--   s1
-- elif c2:
--   s2
-- else:
--   s3
ruleS32 :: SRule
ruleS32 = _stmtSeq (_singleIf _any _any) (_conditional <| hasElse)
             |> \ (pre, (c1, s1), (guards, Just elseBody), suf) ->
                    block (pre ++ [Conditional ((c1, s1) : guards) (Just elseBody)] ++ suf)
              :@ RuleS32
  where
    hasElse (_, end) = end /= Nothing

-- if c1:
--   s1
-- else:
--   s2
--   if c2:
--     s3
-- ->
-- if c1:
--   s1
-- elif c2:
--   s3
-- else:
--   s2
-- if c1:
--   s1
--   if c2:
--     s2
-- else:
--   s3
-- ->
-- if c1:
--   s1
-- elif c2:
--   s2
-- else:
--   s3
ruleS34 :: SRule
ruleS34 = _ifElse _any (_lastStmt (_singleIf _any _any) <| \ (pre, _) -> not (null pre)) _any
             |> \ (c1, (pre, (c2, s2)), s3) ->
                    let s1 = case pre of
                               [st]  -> st
                               stmts -> Block stmts
                    in Conditional [(c1, s1), (c2, s2)] (Just s3)
              :@ RuleS34

ruleS33 :: SRule
ruleS33 = _ifElse _any _any (_lastStmt (_singleIf _any _any) <| \ (pre, _) -> not (null pre))
             |> \ (c1, s1, (pre, (c2, s3))) ->
                    let newElse = case pre of
                                    [st]  -> st
                                    stmts -> Block stmts
                    in Conditional [(c1, s1), (c2, s3)] (Just newElse)
              :@ RuleS33

-- while c: s1; s2  >=>  while c: s2; s1
ruleS35 :: SRule
ruleS35 = _while _any (_stmtSeq _any _any)
             |> \ (c, (pre, s1, s2, suf)) ->
                    While c (block (pre ++ [s2, s1] ++ suf))
              :@ RuleS35

-- x = +1  >=>  x = x + 1
ruleS41 :: SRule
ruleS41 = (_assign _any (_any <| isPlusOne))
             |> \ (x, _) -> (x := Add (Var x) (Lit 1))
              :@ RuleS41
  where
    isPlusOne (UPlus (Lit 1)) = True
    isPlusOne _              = False

-- x = -1  >=>  x = x - 1
ruleS40 :: SRule
ruleS40 = (_assign _any (_any <| isMinusOne))
             |> \ (x, _) -> (x := Sub (Var x) (Lit 1))
              :@ RuleS40
  where
    isMinusOne (Lit (-1))       = True
    isMinusOne (UMinus (Lit 1)) = True
    isMinusOne _                = False

-- while c: body; s  >=>  while c: body; s  [s moved into loop]
ruleS39 :: SRule
ruleS39 = _stmtSeq (_while _any _any) _any
             |> \ (pre, (c, body), s, suf) ->
                    block (pre ++ [While c (block [body, s])] ++ suf)
              :@ RuleS39

-- x = n (n /= 10)  >=>  x = 10
ruleS38 :: SRule
ruleS38 = (_assign _any (_lit (_any <| (/= 10))))
             |> \ (x, _) -> (x := Lit 10)
              :@ RuleS38

-- x = n (n /= 1)  >=>  x = 1
ruleS38b :: SRule
ruleS38b = (_assign _any (_lit (_any <| (/= 1))))
             |> \ (x, _) -> (x := Lit 1)
              :@ RuleS38b

-- while c(x): body  >=>  while c(x): body; x = x - 1
ruleS37 :: SRule
ruleS37 = (_while (_any <| \c -> S.size (variablesE c) == 1) _any)
             |> \ (c, body) ->
                    let x = S.findMin (variablesE c)
                    in While c (block [body, x := Sub (Var x) (Lit 1)])
              :@ RuleS37

-- while c(x): body  >=>  while c(x): body; x = x + 1
ruleS59 :: SRule
ruleS59 = (_while (_any <| \c -> S.size (variablesE c) == 1) _any)
             |> \ (c, body) ->
                    let x = S.findMin (variablesE c)
                    in While c (block [body, x := Add (Var x) (Lit 1)])
              :@ RuleS59

-- while c: s  >=>  while x <= 10: s   where x is the sole variable in c
ruleS57 :: SRule
ruleS57 = (_while (_any <| \c -> S.size (variablesE c) == 1) _any)
             |> \ (c, body) ->
                    let x = S.findMin (variablesE c)
                    in While (LessThanEquals (Var x) (Lit 10)) body
              :@ RuleS57

-- while c(x): body  >=>  while c(x): print(x); body
ruleS42 :: SRule
ruleS42 = (_while (_any <| \c -> S.size (variablesE c) == 1) _any)
             |> \ (c, body) ->
                    let x = S.findMin (variablesE c)
                    in While c (block [Expr (Call (FunId "print") [Var x]), body])
              :@ RuleS42

-- print(x)  >=>  print(11 - x)
ruleS43 :: SRule
ruleS43 = _print (_var _any)
             |> \ x -> Expr (Call (FunId "print") [Sub (Lit 11) (Var x)])
              :@ RuleS43

-- x = x + 1  >=>  x = x - 1
ruleS36 :: SRule
ruleS36 = (_assign _any (_add (_var _any) (_lit _any))
             <| \ (x, (y, _)) -> x == y)
             |> \ (x, (_, n)) -> (x := Sub (Var x) (Lit n))
              :@ RuleS36

-- x = x - n  (x -= n)  >=>  x = x + n  (x += n)
ruleS52 :: SRule
ruleS52 = (_assign _any (_sub (_var _any) (_lit _any))
             <| \ (x, (y, _)) -> x == y)
             |> \ (x, (_, n)) -> (x := Add (Var x) (Lit n))
              :@ RuleS52


-- if warm: s -> if warm >= 5: s
ruleS44 :: SRule
ruleS44 = _singleIf (_var (_eq "warm")) _any
            |> \(_, s) -> Conditional [(GreaterThanEquals (Var "warm") (Lit 5), s)] Nothing
             :@ RuleS44

-- if heet: s -> if heet >= 3: s
ruleS45 :: SRule
ruleS45 = _singleIf (_var (_eq "heet")) _any
            |> \(_, s) -> Conditional [(GreaterThanEquals (Var "heet") (Lit 3), s)] Nothing
             :@ RuleS45

-- if warm and heet: s -> if warm >= 5 and heet >= 3: s
ruleS46 :: SRule
ruleS46 = _singleIf (_and (_var (_eq "warm")) (_var (_eq "heet"))) _any
            |> \(_, s) -> Conditional [(And (GreaterThanEquals (Var "warm") (Lit 5))
                                           (GreaterThanEquals (Var "heet") (Lit 3)), s)] Nothing
             :@ RuleS46

-- if c1: s1; ...  >=>  if warm >= 5 and heet >= 3: s1; ...   [first condition replaced]
ruleS62 :: SRule
ruleS62 = (_conditional <| \(guards, _) -> not (null guards))
            |> \((_, s1) : rest, end) ->
                   Conditional ((And (GreaterThanEquals (Var "warm") (Lit 5))
                                      (GreaterThanEquals (Var "heet") (Lit 3)), s1) : rest) end
             :@ RuleS62

-- if c: s  >=>  if x % 2 != 0: s   where x is the sole variable in c
ruleS56 :: SRule
ruleS56 = _singleIf (_any <| \c -> S.size (variablesE c) == 1) _any
             |> \ (c, s) ->
                    let x = S.findMin (variablesE c)
                    in Conditional [(NotEquals (Mod (Var x) (Lit 2)) (Lit 0), s)] Nothing
              :@ RuleS56

-- if c1: s1; if c2: s2 -> if c1 and c2: s1   [s2 dropped]
ruleS47 :: SRule
ruleS47 = _stmtSeq (_singleIf _any _any) (_singleIf _any _any)
            |> \(pre, (c1, s1), (c2, _), suf) ->
                   block (pre ++ [Conditional [(And c1 c2, s1)] Nothing] ++ suf)
             :@ RuleS47

-- if c1: (if c2: s) -> if c1 and c2: s
ruleS48 :: SRule
ruleS48 = _singleIf _any (_singleIf _any _any)
            |> \(c1, (c2, s)) -> Conditional [(And c1 c2, s)] Nothing
             :@ RuleS48

-- if c1: s1; elif c2: s2; else: s3 -> if c1 and c2: s1   [s2, s3 dropped]
ruleS49 :: SRule
ruleS49 = (_conditional <| \(guards, end) -> length guards == 2 && end /= Nothing)
            |> \([(c1, s1), (c2, _)], _) -> Conditional [(And c1 c2, s1)] Nothing
             :@ RuleS49

-- if cond: s1; else: s2 -> if cond: s1   [else dropped unconditionally]
ruleS50 :: SRule
ruleS50 = _ifElse _any _any _any
            |> \(cond, s, _) -> Conditional [(cond, s)] Nothing
             :@ RuleS50

-- if c1: s1; elif c2: s2 -> if c1 and c2: s1   [s2 dropped]
ruleS51 :: SRule
ruleS51 = (_conditional <| \(guards, end) -> length guards == 2 && end == Nothing)
            |> \([(c1, s1), (c2, _)], _) -> Conditional [(And c1 c2, s1)] Nothing
             :@ RuleS51

applyEverywhereSS :: SRule -> Stmt RuleName -> RW (Stmt RuleName)
applyEverywhereSS r = schemeS (\x -> (\ x' -> (r x')) (normalizeS S.empty x)) pure
{-
  where
    go1 (SChoose n msg s1 s2)  =  SChoose n msg <$> go1 s1 <*> go1 s2
    go1 s  = go2 s >>= r

    go2 (Block ss)    =  Block <$> traverse go1 ss
    go2 (x := e)      =  pure (x := e)
    go2 (Expr e)      =  pure (Expr e)
    go2 Pass          =  pure Pass
    go2 (AnnAssign e1 e2) = pure (AnnAssign e1 e2)
-}

program = Block ["x" := Lit 0, printStmt [Var "x"]]

program1 = printStmt [Var "nul"]

program2 = Block ["x" := Var "input", printStmt [Var "x"]]

program3 = Block [
            printStmt [SLit "Give a temperature."],
            printStmt [Var "x"]
           ]

rewriteWith :: [(RuleName, ERule)] -> [(RuleName, SRule)] -> Stmt RuleName -> RW (Stmt RuleName)
rewriteWith erules srules p =
  foldrM (\ (rn, r) p -> applyEverywhereES r p) p erules >>= \p' -> 
    foldrM (\ (rn, r) p -> applyEverywhereSS r p) p' srules


rewrite :: Int -> Stmt RuleName -> RW (Stmt RuleName)
rewrite rs p = rewriteWith erules srules p
  where (erules, srules) = ruleset rs

ruleset :: Int -> ([(RuleName, ERule)], [(RuleName, SRule)])
ruleset 4 =
  ( [ (RuleE11,  ruleE11),  (RuleE30,  ruleE30),  (RuleE8,   ruleE8),   (RuleE3,   ruleE3),   (RuleE28,  ruleE28)
    , (RuleE21a, ruleE21a), (RuleE21b, ruleE21b), (RuleE21c, ruleE21c), (RuleE21d, ruleE21d), (RuleE21e, ruleE21e)
    , (RuleE21f, ruleE21f), (RuleE21g, ruleE21g), (RuleE21h, ruleE21h)
    , (RuleE10b, ruleE10b ["Geef een getal"])
    , (RuleE6,   ruleE6 ["Geef een getal", "even", "oneven"])
    , (RuleE10,  ruleE10),  (RuleE18,  ruleE18),  (RuleE2,   ruleE2),   (RuleE10,  ruleE10)
    , (RuleE31,  ruleE31),  (RuleE29b, ruleE29b) ]
  , [ (RuleS30, ruleS30), (RuleS28, ruleS28), (RuleS27, ruleS27), (RuleS26, ruleS26), (RuleS25, ruleS25)
    , (RuleS24, ruleS24), (RuleS10, ruleS10), (RuleS16, ruleS16), (RuleS23, ruleS23), (RuleS21, ruleS21)
    , (RuleS22, ruleS22), (RuleS29, ruleS29), (RuleS12, ruleS12), (RuleS13, ruleS13), (RuleS2,  ruleS2)
    , (RuleS31, ruleS31) ]
  )
ruleset rs = (erules, srules)
  where
   erules = customErules ++
            [ (RuleE18,  ruleE18)
            , (RuleE2,   ruleE2)
            , (RuleE6e,  ruleE6e)
            , (RuleE6d,  ruleE6d)
            , (RuleE6g,  ruleE6g)
            , (RuleE11,  ruleE11)
            , (RuleE10,  ruleE10)
            , (RuleE3,   ruleE3)
            -- , (RuleE4, ruleE4), redundant
            , (RuleE10b, ruleE10b questions)
            ] ++
              map (\r -> (RuleE6b, r)) (map ruleE6b responses)
              ++
            [ (RuleE6,   ruleE6 (responses ++ questions))
            , (RuleE7,   ruleE7)
            , (RuleE8,   ruleE8)
            , (RuleE9,   ruleE9)
            , (RuleE14,  ruleE14)
            , (RuleE15,  ruleE15)
            , (RuleE16,  ruleE16)
            , (RuleE17,  ruleE17)
            , (RuleE19,  ruleE19)
            , (RuleE20a, ruleE20a)
            , (RuleE20b, ruleE20b)
            , (RuleE21,  ruleE21)
            , (RuleE21a, ruleE21a)
            , (RuleE21b, ruleE21b)
            , (RuleE21c, ruleE21c)
            , (RuleE21d, ruleE21d)
            , (RuleE21e, ruleE21e)
            , (RuleE21f, ruleE21f)
            , (RuleE21g, ruleE21g)
            , (RuleE21h, ruleE21h)
            , (RuleE22,  ruleE22)
            , (RuleE22b, ruleE22b)
            , (RuleE23,  ruleE23)
            , (RuleE23b, ruleE23b)
            , (RuleE23c, ruleE23c)
            , (RuleE23d, ruleE23d)
            , (RuleE23e, ruleE23e)
            , (RuleE24,  ruleE24)
            , (RuleE25,  ruleE25)
            , (RuleE26,  ruleE26)
            , (RuleE27,  ruleE27)
            , (RuleE27b, ruleE27b)
            ]
   srules = customSrules ++
            [ (RuleS10,  ruleS10)
            , (RuleS10b, ruleS10b)
            , (RuleS2,   ruleS2)
            , (RuleS4a,  ruleS4a preresponse)
            , (RuleS4b,  ruleS4b preresponse)
            , (RuleS5,   ruleS5)
            , (RuleS6a,  ruleS6a)
            , (RuleS6b,  ruleS6b)
            , (RuleS7a,  ruleS7a preresponse)
            , (RuleS7b,  ruleS7b preresponse)
            , (RuleS9,   ruleS9)
            , (RuleS0,   ruleS0)
            , (RuleS13,  ruleS13)
            , (RuleS12,  ruleS12)
            , (RuleS14,  ruleS14)
            , (RuleS15a, ruleS15a)
            , (RuleS15b, ruleS15b)
            , (RuleS16,  ruleS16)
            , (RuleS17,  ruleS17)
            , (RuleS18,  ruleS18)
            , (RuleS19,  ruleS19)
            ]
   questions = [ ["Wat is de lengte?", "Wat is de breedte?"]
               , ["Wat is de lengte?", "Wat is de breedte?"]
               , ["Hoe oud ben je?"]
               ] !! (rs - 1)
   preresponse = [ "De oppervlakte is"
                 , "De omtrek is"
                 , "Je moet"
                 ] !! (rs - 1)
   responses = preresponse :
                 [ []
                 , []
                 , ["lengtes lopen."]
                 ] !! (rs - 1)
   customErules = [ [(RuleE6c, ruleE6c),  (RuleE13a, ruleE13a), (RuleE13b, ruleE13b)]
                  , [(RuleE6c, ruleE6c),  (RuleE13e, ruleE13e), (RuleE13f, ruleE13f)]
                  , [(RuleE13c, ruleE13c),(RuleE13d, ruleE13d), (RuleE6f,  ruleE6f "lengtes lopen.")]
                  ] !! (rs - 1)
   customSrules = [ [(RuleS11,  ruleS11)]
                  , [(RuleS11b, ruleS11b)]
                  , [(RuleS11c, ruleS11c), (RuleS11d, ruleS11d), (RuleS4c, ruleS4c "Je moet" "lengtes lopen."), (RuleS4d, ruleS4d "Je moet" "lengtes lopen."), (RuleS9b, ruleS9b "lengtes lopen.")]
                  ] !! (rs - 1)

-- * YAML Ruleset Parsing * --

data RuleSpec = RuleSpec String [String]

instance FromJSON RuleSpec where
  parseJSON (String s) = pure (RuleSpec (T.unpack s) [])
  parseJSON v = withObject "rule" (\o -> do
    (name :: T.Text) <- o .: "name"
    mVal <- o .:? "args"
    args <- maybe (pure []) parseRuleArgs mVal
    pure (RuleSpec (T.unpack name) args)) v

parseRuleArgs :: Value -> Parser [String]
parseRuleArgs (String s) = pure [T.unpack s]
parseRuleArgs v          = map T.unpack <$> (parseJSON v :: Parser [T.Text])

data RulesetYaml = RulesetYaml [RuleSpec] [RuleSpec]

instance FromJSON RulesetYaml where
  parseJSON = withObject "ruleset" $ \o ->
    RulesetYaml <$> o .: "expression_rules" <*> o .: "statement_rules"

data RuleName
  -- Expression rules
  = RuleE2  | RuleE3
  | RuleE6  | RuleE6b | RuleE6c | RuleE6d | RuleE6e | RuleE6f | RuleE6g
  | RuleE7  | RuleE8  | RuleE9
  | RuleE10 | RuleE10b | RuleE10c | RuleE10d
  | RuleE11
  | RuleE13a | RuleE13b | RuleE13c | RuleE13d | RuleE13e | RuleE13f
  | RuleE14 | RuleE15 | RuleE16 | RuleE17 | RuleE18 | RuleE19
  | RuleE20a | RuleE20b
  | RuleE21  | RuleE21a | RuleE21b | RuleE21c | RuleE21d | RuleE21e
  | RuleE21f | RuleE21g | RuleE21h | RuleE21i | RuleE21j | RuleE21k
  | RuleE21l | RuleE21m | RuleE21n | RuleE21o | RuleE21p | RuleE21q
  | RuleE22  | RuleE22b
  | RuleE23  | RuleE23b | RuleE23c | RuleE23d | RuleE23e
  | RuleE24  | RuleE25  | RuleE26
  | RuleE27  | RuleE27b
  | RuleE28  | RuleE29  | RuleE29b
  | RuleE30  | RuleE31
  | RuleE32  | RuleE33  | RuleE34  | RuleE34b | RuleE35  | RuleE36  | RuleE37
  | RuleE38  | RuleE38b | RuleE38c | RuleE38d | RuleE38e
  | RuleE39  | RuleE39b | RuleE39c
  | RuleE40  | RuleE41
  -- Statement rules
  | RuleS0  | RuleS2   | RuleS3   | RuleS5
  | RuleS4a | RuleS4b  | RuleS4c  | RuleS4d
  | RuleS6a | RuleS6b
  | RuleS7a | RuleS7b | RuleS8
  | RuleS9  | RuleS9b
  | RuleS10 | RuleS10b
  | RuleS11 | RuleS11b | RuleS11c | RuleS11d
  | RuleS12 | RuleS13  | RuleS14
  | RuleS15a | RuleS15b
  | RuleS16 | RuleS17  | RuleS18  | RuleS19
  | RuleS20 | RuleS21  | RuleS22  | RuleS23  | RuleS24  | RuleS25
  | RuleS26 | RuleS27  | RuleS28  | RuleS29
  | RuleS30 | RuleS31  | RuleS32  | RuleS33  | RuleS34  | RuleS35
  | RuleS36 | RuleS37  | RuleS38  | RuleS38b | RuleS39
  | RuleS40 | RuleS41  | RuleS42  | RuleS43
  | RuleS44 | RuleS45  | RuleS46  | RuleS47  | RuleS48
  | RuleS49 | RuleS50  | RuleS51 | RuleS52 | RuleS53 | RuleS54
  | RuleS55 | RuleS56  | RuleS57
  | RuleS58 | RuleS59  | RuleS60 | RuleS61 | RuleS62
  | RuleAux RuleName
  deriving (Show, Read, Eq, Ord)

allRuleNames :: [RuleName]
allRuleNames =
  [ RuleE2,  RuleE3
  , RuleE6,  RuleE6b, RuleE6c, RuleE6d, RuleE6e, RuleE6f, RuleE6g
  , RuleE7,  RuleE8,  RuleE9
  , RuleE10, RuleE10b, RuleE10c, RuleE10d
  , RuleE11
  , RuleE13a, RuleE13b, RuleE13c, RuleE13d, RuleE13e, RuleE13f
  , RuleE14, RuleE15, RuleE16, RuleE17, RuleE18, RuleE19
  , RuleE20a, RuleE20b
  , RuleE21,  RuleE21a, RuleE21b, RuleE21c, RuleE21d, RuleE21e
  , RuleE21f, RuleE21g, RuleE21h, RuleE21i, RuleE21j, RuleE21k
  , RuleE21l, RuleE21m, RuleE21n, RuleE21o, RuleE21p, RuleE21q
  , RuleE22,  RuleE22b
  , RuleE23,  RuleE23b, RuleE23c, RuleE23d, RuleE23e
  , RuleE24,  RuleE25,  RuleE26
  , RuleE27,  RuleE27b
  , RuleE28,  RuleE29,  RuleE29b
  , RuleE30,  RuleE31
  , RuleE32,  RuleE33,  RuleE34,  RuleE34b, RuleE35,  RuleE36,  RuleE37
  , RuleE38,  RuleE38b, RuleE38c, RuleE38d, RuleE38e
  , RuleE39,  RuleE39b, RuleE39c
  , RuleE40,  RuleE41
  , RuleS0,  RuleS2,  RuleS3,  RuleS5
  , RuleS4a, RuleS4b, RuleS4c, RuleS4d
  , RuleS6a, RuleS6b
  , RuleS7a, RuleS7b, RuleS8
  , RuleS9,  RuleS9b
  , RuleS10, RuleS10b
  , RuleS11, RuleS11b, RuleS11c, RuleS11d
  , RuleS12, RuleS13,  RuleS14
  , RuleS15a, RuleS15b
  , RuleS16, RuleS17,  RuleS18,  RuleS19
  , RuleS20, RuleS21,  RuleS22,  RuleS23,  RuleS24,  RuleS25
  , RuleS26, RuleS27,  RuleS28,  RuleS29
  , RuleS30, RuleS31,  RuleS32,  RuleS33,  RuleS34,  RuleS35
  , RuleS36, RuleS37,  RuleS38,  RuleS38b, RuleS39
  , RuleS40, RuleS41,  RuleS42,  RuleS43
  , RuleS44, RuleS45,  RuleS46,  RuleS47,  RuleS48
  , RuleS49, RuleS50,  RuleS51, RuleS52, RuleS53, RuleS54
  , RuleS55, RuleS56,  RuleS57
  , RuleS58, RuleS59,  RuleS60, RuleS61, RuleS62
  ]

ruleNameStr :: RuleName -> String
ruleNameStr (RuleAux r) = "_" ++ ruleNameStr r ++ "Aux"
ruleNameStr r           = let (h:t) = show r in toLower h : t

ruleAcronym :: RuleName -> String
ruleAcronym RuleE2    = "InputCall"
ruleAcronym RuleE3    = "FloatToInt"
ruleAcronym RuleE6    = "NearestString"
ruleAcronym RuleE6b   = "ExtendPrefix"
ruleAcronym RuleE6c   = "DropSuffix"
ruleAcronym RuleE6d   = "WrapVarStr"
ruleAcronym RuleE6e   = "WrapMulStr"
ruleAcronym RuleE6f   = "ExtendSuffix"
ruleAcronym RuleE6g   = "IntToStr"
ruleAcronym RuleE7    = "DotToMul"
ruleAcronym RuleE8    = "FixFunctionName"
ruleAcronym RuleE9    = "PrintToInputInt"
ruleAcronym RuleE10   = "FoldPrintPrompt"
ruleAcronym RuleE10b  = "AddInputPrompt"
ruleAcronym RuleE10c  = "FixInputPrompt"
ruleAcronym RuleE10d  = "FixPrintString"
ruleAcronym RuleE11   = "StrToInt"
ruleAcronym RuleE13a  = "FixPrintArea"
ruleAcronym RuleE13b  = "FixStrArea"
ruleAcronym RuleE13c  = "FixStrDistance"
ruleAcronym RuleE13d  = "FixPrintDistance"
ruleAcronym RuleE13e  = "FixStrPerimeter"
ruleAcronym RuleE13f  = "FixPrintPerimeter"
ruleAcronym RuleE14   = "UnwrapSingleton"
ruleAcronym RuleE15   = "TupleToFloat"
ruleAcronym RuleE16   = "PrintTupleToCall"
ruleAcronym RuleE17   = "TupleToPrint"
ruleAcronym RuleE18   = "FixVarName"
ruleAcronym RuleE19   = "StringToVar"
ruleAcronym RuleE20a  = "SplitConcatVars"
ruleAcronym RuleE20b  = "SplitXVars"
ruleAcronym RuleE21   = "DivToIntDiv"
ruleAcronym RuleE21a  = "DivToMod"
ruleAcronym RuleE21b  = "IntDivToMod"
ruleAcronym RuleE21c  = "LeqToEq"
ruleAcronym RuleE21d  = "NeqToEq"
ruleAcronym RuleE21e  = "LtToGeq"
ruleAcronym RuleE21f  = "GtToGeq"
ruleAcronym RuleE21g  = "LeqToGeq"
ruleAcronym RuleE21h  = "OrToAnd"
ruleAcronym RuleE21i  = "GtToLt"
ruleAcronym RuleE21j  = "LtToGt"
ruleAcronym RuleE21k  = "GeqToGt"
ruleAcronym RuleE21l  = "LeqToLt"
ruleAcronym RuleE21m  = "GeqToLeq"
ruleAcronym RuleE21n  = "LtToLeq"
ruleAcronym RuleE21o  = "GtToLeq"
ruleAcronym RuleE21p  = "EqToNeq"
ruleAcronym RuleE21q  = "BAndToAnd"
ruleAcronym RuleE22   = "InputInputToIntInput"
ruleAcronym RuleE22b  = "InputInput0ToIntInput"
ruleAcronym RuleE23   = "InputIntToIntInput"
ruleAcronym RuleE23b  = "InputInt0ToIntInput"
ruleAcronym RuleE23c  = "InputFunToIntInput"
ruleAcronym RuleE23d  = "IntStrToIntInput"
ruleAcronym RuleE23e  = "StrPrintToIntInput"
ruleAcronym RuleE24   = "FlattenNestedPrint"
ruleAcronym RuleE25   = "MergePrintAdd"
ruleAcronym RuleE26   = "MulStrToAdd"
ruleAcronym RuleE27   = "DropInputArg"
ruleAcronym RuleE27b  = "IntLiteralToInput"
ruleAcronym RuleE28   = "ModToEquality"
ruleAcronym RuleE29   = "DropVarFromPrint"
ruleAcronym RuleE29b  = "DropFirstPrintArgs"
ruleAcronym RuleE30   = "UndefinedVarToString"
ruleAcronym RuleE31   = "LetterOToZero"
ruleAcronym RuleE32   = "NormalizeGtThreshold"
ruleAcronym RuleE33   = "NormalizeLtThreshold"
ruleAcronym RuleE34   = "NormalizeLeqThreshold"
ruleAcronym RuleE34b  = "NormalizeLeqThreshold10"
ruleAcronym RuleE35   = "NormalizeGeqThreshold"
ruleAcronym RuleE36   = "ComplexCondToSignCmp"
ruleAcronym RuleE37   = "EqToGt"
ruleAcronym RuleE39   = "NormalizeGeq25"
ruleAcronym RuleE39b  = "NormalizeGeq30"
ruleAcronym RuleE39c  = "PrintEmptyToHittegolf"
ruleAcronym RuleE40   = "NormalizeWarmGeq5"
ruleAcronym RuleE41   = "NormalizeHeetGeq3"
ruleAcronym RuleE38   = "DropStringPrefix"
ruleAcronym RuleE38b  = "DropPrintFirstLiteral"
ruleAcronym RuleE38c  = "DropPrintLastLiteral"
ruleAcronym RuleE38d  = "DropPrintInt"
ruleAcronym RuleE38e  = "DropPrintFloat"
ruleAcronym RuleS4a   = "AddPrintPrefix"
ruleAcronym RuleS4b   = "AddPrintPrefixMul"
ruleAcronym RuleS4c   = "AddPrintPrefixSuffix"
ruleAcronym RuleS4d   = "AddPrintPrefixSuffixAdd"
ruleAcronym RuleS7a   = "VarStmtToPrint"
ruleAcronym RuleS7b   = "MulStmtToPrint"
ruleAcronym RuleS8    = "MulExprToPrint"
ruleAcronym RuleS9b   = "AddPrintSuffix"
ruleAcronym RuleS0    = "RemovePrintAssign"
ruleAcronym RuleS2    = "WrapInputInt"
ruleAcronym RuleS3    = "VarToVarName"
ruleAcronym RuleS5    = "PrintAssignToInput"
ruleAcronym RuleS6a   = "MergePrintAddStmt"
ruleAcronym RuleS6b   = "RemoveNestedPrint"
ruleAcronym RuleS9    = "Drop3rdPrintArg"
ruleAcronym RuleS10   = "DropPrintStmt"
ruleAcronym RuleS10b  = "DropVarStmt"
ruleAcronym RuleS11   = "FixFormulaArea"
ruleAcronym RuleS11b  = "FixFormulaPerimeter"
ruleAcronym RuleS11c  = "FixFormulaDistance1Var"
ruleAcronym RuleS11d  = "FixFormulaDistance2Var"
ruleAcronym RuleS12   = "AnnotationToPrint"
ruleAcronym RuleS13   = "AnnotationToAssign"
ruleAcronym RuleS14   = "LiteralToInput"
ruleAcronym RuleS15a  = "EqStmtToAssign"
ruleAcronym RuleS15b  = "EqStmtToAssignFlip"
ruleAcronym RuleS16   = "InputStmtToPrint"
ruleAcronym RuleS17   = "PrintAssignToInt"
ruleAcronym RuleS18   = "AddVarToPrint"
ruleAcronym RuleS19   = "InputUndefToAssign"
ruleAcronym RuleS20   = "NestedIfToElif"
ruleAcronym RuleS21   = "DetachedIfToGuard"
ruleAcronym RuleS22   = "ElseCondToGuard"
ruleAcronym RuleS23   = "StringStmtToPrint"
ruleAcronym RuleS24   = "MergeNextIntoElse"
ruleAcronym RuleS25   = "HoistLastToElse"
ruleAcronym RuleS26   = "FixEvenOddCondition"
ruleAcronym RuleS27   = "TwoGuardToIfElse"
ruleAcronym RuleS28   = "AddOnevenElse"
ruleAcronym RuleS29   = "TwoIfsToIfElse"
ruleAcronym RuleS30   = "FlattenElseIf"
ruleAcronym RuleS31   = "UndefinedVarToPrint"
ruleAcronym RuleS32   = "IfAndIfElseToChain"
ruleAcronym RuleS33   = "HoistElseIfToElif"
ruleAcronym RuleS34   = "HoistIfBodyIfToElif"
ruleAcronym RuleS35   = "SwapWhileBodyStmts"
ruleAcronym RuleS36   = "IncrToDecr"
ruleAcronym RuleS37   = "AddDecrToWhileBody"
ruleAcronym RuleS38   = "NormalizeInitToTen"
ruleAcronym RuleS38b  = "NormalizeInitToOne"
ruleAcronym RuleS39   = "MovePrintIntoWhile"
ruleAcronym RuleS40   = "NegLitToDecr"
ruleAcronym RuleS41   = "PosLitToIncr"
ruleAcronym RuleS42   = "AddPrintToWhileStart"
ruleAcronym RuleS43   = "PrintXToPrint11MinusX"
ruleAcronym RuleS44   = "WarmCondToGeq5"
ruleAcronym RuleS45   = "HeetCondToGeq3"
ruleAcronym RuleS46   = "WarmHeetCondToGeq"
ruleAcronym RuleS47   = "MergeIfsDropSecondBody"
ruleAcronym RuleS48   = "NestedIfToAndCond"
ruleAcronym RuleS49   = "MergeIfElifElseDropSecondBody"
ruleAcronym RuleS50   = "DropElse"
ruleAcronym RuleS51   = "MergeIfElifDropSecondBody"
ruleAcronym RuleS52   = "DecrToIncr"
ruleAcronym RuleS53   = "InputIntAssignToLiteral"
ruleAcronym RuleS54   = "HoistIncrOutOfIf"
ruleAcronym RuleS55   = "PrintToOddCond"
ruleAcronym RuleS56   = "IfCondToOddCond"
ruleAcronym RuleS57   = "WhileCondToLeq10"
ruleAcronym RuleS58   = "StringToPrintVar"
ruleAcronym RuleS59   = "AddIncrToWhileBody"
ruleAcronym RuleS60   = "SwapIncrAndIf"
ruleAcronym RuleS61   = "InputInt0AssignToLiteral"
ruleAcronym RuleS62   = "FirstCondToWarmHeet"

ruleCost :: RuleName -> Int
ruleCost r | r `elem` [ RuleE13a, RuleE13b, RuleE13c, RuleE13d, RuleE13e, RuleE13f
                       , RuleE36
                       , RuleS11, RuleS11b, RuleS11c, RuleS11d
                       , RuleS56, RuleS57 ]
                       = 3
ruleCost r | r `elem` [ RuleS62 ]
                       = 4
ruleCost (RuleAux _) = 0
ruleCost _           = 1

lookupERule :: String -> [String] -> Maybe ERule
lookupERule "ruleE2"   []  = Just ruleE2
lookupERule "ruleE3"   []  = Just ruleE3
lookupERule "ruleE6"   ss  = Just (ruleE6 ss)
lookupERule "ruleE6b"  [s] = Just (ruleE6b s)
lookupERule "ruleE6c"  []  = Just ruleE6c
lookupERule "ruleE6d"  []  = Just ruleE6d
lookupERule "ruleE6e"  []  = Just ruleE6e
lookupERule "ruleE6f"  [s] = Just (ruleE6f s)
lookupERule "ruleE6g"  []  = Just ruleE6g
lookupERule "ruleE7"   []  = Just ruleE7
lookupERule "ruleE8"   []  = Just ruleE8
lookupERule "ruleE9"   []  = Just ruleE9
lookupERule "ruleE10"  []  = Just ruleE10
lookupERule "ruleE10b" ss  = Just (ruleE10b ss)
lookupERule "ruleE10c" ss  = Just (ruleE10c ss)
lookupERule "ruleE10d" ss  = Just (ruleE10d ss)
lookupERule "ruleE11"  []  = Just ruleE11
lookupERule "ruleE13a" []  = Just ruleE13a
lookupERule "ruleE13b" []  = Just ruleE13b
lookupERule "ruleE13c" []  = Just ruleE13c
lookupERule "ruleE13d" []  = Just ruleE13d
lookupERule "ruleE13e" []  = Just ruleE13e
lookupERule "ruleE13f" []  = Just ruleE13f
lookupERule "ruleE14"  []  = Just ruleE14
lookupERule "ruleE15"  []  = Just ruleE15
lookupERule "ruleE16"  []  = Just ruleE16
lookupERule "ruleE17"  []  = Just ruleE17
lookupERule "ruleE18"  []  = Just ruleE18
lookupERule "ruleE19"  []  = Just ruleE19
lookupERule "ruleE20a" []  = Just ruleE20a
lookupERule "ruleE20b" []  = Just ruleE20b
lookupERule "ruleE21"  []  = Just ruleE21
lookupERule "ruleE21a" []  = Just ruleE21a
lookupERule "ruleE21b" []  = Just ruleE21b
lookupERule "ruleE21c" []  = Just ruleE21c
lookupERule "ruleE21d" []  = Just ruleE21d
lookupERule "ruleE21e" []  = Just ruleE21e
lookupERule "ruleE21f" []  = Just ruleE21f
lookupERule "ruleE21g" []  = Just ruleE21g
lookupERule "ruleE21h" []  = Just ruleE21h
lookupERule "ruleE21i" []  = Just ruleE21i
lookupERule "ruleE21j" []  = Just ruleE21j
lookupERule "ruleE21k" []  = Just ruleE21k
lookupERule "ruleE21l" []  = Just ruleE21l
lookupERule "ruleE21m" []  = Just ruleE21m
lookupERule "ruleE21n" []  = Just ruleE21n
lookupERule "ruleE21o" []  = Just ruleE21o
lookupERule "ruleE21p" []  = Just ruleE21p
lookupERule "ruleE21q" []  = Just ruleE21q
lookupERule "ruleE22"  []  = Just ruleE22
lookupERule "ruleE22b" []  = Just ruleE22b
lookupERule "ruleE23"  []  = Just ruleE23
lookupERule "ruleE23b" []  = Just ruleE23b
lookupERule "ruleE23c" []  = Just ruleE23c
lookupERule "ruleE23d" []  = Just ruleE23d
lookupERule "ruleE23e" []  = Just ruleE23e
lookupERule "ruleE24"  []  = Just ruleE24
lookupERule "ruleE25"  []  = Just ruleE25
lookupERule "ruleE26"  []  = Just ruleE26
lookupERule "ruleE27"  []  = Just ruleE27
lookupERule "ruleE27b" []  = Just ruleE27b
lookupERule "ruleE28"  []  = Just ruleE28
lookupERule "ruleE29"  []  = Just ruleE29
lookupERule "ruleE29b" []  = Just ruleE29b
lookupERule "ruleE30"  []  = Just ruleE30
lookupERule "ruleE31"  []  = Just ruleE31
lookupERule "ruleE32"  []  = Just ruleE32
lookupERule "ruleE33"  []  = Just ruleE33
lookupERule "ruleE34"  []  = Just ruleE34
lookupERule "ruleE34b" []  = Just ruleE34b
lookupERule "ruleE35"  []  = Just ruleE35
lookupERule "ruleE36"  []  = Just ruleE36
lookupERule "ruleE37"  []  = Just ruleE37
lookupERule "ruleE38"  []  = Just ruleE38
lookupERule "ruleE38b" []  = Just ruleE38b
lookupERule "ruleE38c" []  = Just ruleE38c
lookupERule "ruleE38d" []  = Just ruleE38d
lookupERule "ruleE38e" []  = Just ruleE38e
lookupERule "ruleE39"  []  = Just ruleE39
lookupERule "ruleE39b" []  = Just ruleE39b
lookupERule "ruleE39c" []  = Just ruleE39c
lookupERule "ruleE40"  []  = Just ruleE40
lookupERule "ruleE41"  []  = Just ruleE41
lookupERule _          _   = Nothing

lookupSRule :: String -> [String] -> Maybe SRule
lookupSRule "ruleS0"   []       = Just ruleS0
lookupSRule "ruleS2"   []       = Just ruleS2
lookupSRule "ruleS3"   []       = Just ruleS3
lookupSRule "ruleS4a"  [s]      = Just (ruleS4a s)
lookupSRule "ruleS4b"  [s]      = Just (ruleS4b s)
lookupSRule "ruleS4c"  [s1, s2] = Just (ruleS4c s1 s2)
lookupSRule "ruleS4d"  [s1, s2] = Just (ruleS4d s1 s2)
lookupSRule "ruleS5"   []       = Just ruleS5
lookupSRule "ruleS6a"  []       = Just ruleS6a
lookupSRule "ruleS6b"  []       = Just ruleS6b
lookupSRule "ruleS7a"  [s]      = Just (ruleS7a s)
lookupSRule "ruleS7b"  [s]      = Just (ruleS7b s)
lookupSRule "ruleS9"   []       = Just ruleS9
lookupSRule "ruleS9b"  [s]      = Just (ruleS9b s)
lookupSRule "ruleS10"  []       = Just ruleS10
lookupSRule "ruleS10b" []       = Just ruleS10b
lookupSRule "ruleS11"  []       = Just ruleS11
lookupSRule "ruleS11b" []       = Just ruleS11b
lookupSRule "ruleS11c" []       = Just ruleS11c
lookupSRule "ruleS11d" []       = Just ruleS11d
lookupSRule "ruleS12"  []       = Just ruleS12
lookupSRule "ruleS13"  []       = Just ruleS13
lookupSRule "ruleS14"  []       = Just ruleS14
lookupSRule "ruleS15a" []       = Just ruleS15a
lookupSRule "ruleS15b" []       = Just ruleS15b
lookupSRule "ruleS16"  []       = Just ruleS16
lookupSRule "ruleS17"  []       = Just ruleS17
lookupSRule "ruleS18"  []       = Just ruleS18
lookupSRule "ruleS19"  []       = Just ruleS19
lookupSRule "ruleS20"  []       = Just ruleS20
lookupSRule "ruleS21"  []       = Just ruleS21
lookupSRule "ruleS22"  []       = Just ruleS22
lookupSRule "ruleS23"  []       = Just ruleS23
lookupSRule "ruleS24"  []       = Just ruleS24
lookupSRule "ruleS25"  []       = Just ruleS25
lookupSRule "ruleS26"  []       = Just ruleS26
lookupSRule "ruleS27"  []       = Just ruleS27
lookupSRule "ruleS28"  []       = Just ruleS28
lookupSRule "ruleS29"  []       = Just ruleS29
lookupSRule "ruleS30"  []       = Just ruleS30
lookupSRule "ruleS31"  []       = Just ruleS31
lookupSRule "ruleS32"  []       = Just ruleS32
lookupSRule "ruleS33"  []       = Just ruleS33
lookupSRule "ruleS34"  []       = Just ruleS34
lookupSRule "ruleS35"  []       = Just ruleS35
lookupSRule "ruleS36"  []       = Just ruleS36
lookupSRule "ruleS37"  []       = Just ruleS37
lookupSRule "ruleS38"  []       = Just ruleS38
lookupSRule "ruleS38b" []       = Just ruleS38b
lookupSRule "ruleS39"  []       = Just ruleS39
lookupSRule "ruleS40"  []       = Just ruleS40
lookupSRule "ruleS41"  []       = Just ruleS41
lookupSRule "ruleS42"  []       = Just ruleS42
lookupSRule "ruleS43"  []       = Just ruleS43
lookupSRule "ruleS44"  []       = Just ruleS44
lookupSRule "ruleS45"  []       = Just ruleS45
lookupSRule "ruleS46"  []       = Just ruleS46
lookupSRule "ruleS47"  []       = Just ruleS47
lookupSRule "ruleS48"  []       = Just ruleS48
lookupSRule "ruleS49"  []       = Just ruleS49
lookupSRule "ruleS50"  []       = Just ruleS50
lookupSRule "ruleS51"  []       = Just ruleS51
lookupSRule "ruleS52"  []       = Just ruleS52
lookupSRule "ruleS53"  []       = Just ruleS53
lookupSRule "ruleS54"  []       = Just ruleS54
lookupSRule "ruleS55"  []       = Just ruleS55
lookupSRule "ruleS56"  []       = Just ruleS56
lookupSRule "ruleS57"  []       = Just ruleS57
lookupSRule "ruleS58"  []       = Just ruleS58
lookupSRule "ruleS59"  []       = Just ruleS59
lookupSRule "ruleS60"  []       = Just ruleS60
lookupSRule "ruleS61"  []       = Just ruleS61
lookupSRule "ruleS62"  []       = Just ruleS62
lookupSRule _          _        = Nothing

readRuleName :: String -> Maybe RuleName
readRuleName (h:t) = readMaybe (toUpper h : t)
readRuleName []     = Nothing

resolveERule :: RuleSpec -> Maybe (RuleName, ERule)
resolveERule (RuleSpec n a) = do
  rule <- lookupERule n a
  name <- readRuleName n
  pure (name, rule)

resolveSRule :: RuleSpec -> Maybe (RuleName, SRule)
resolveSRule (RuleSpec n a) = do
  rule <- lookupSRule n a
  name <- readRuleName n
  pure (name, rule)

parseRuleset :: FilePath -> IO (Either String ([(RuleName, ERule)], [(RuleName, SRule)]))
parseRuleset fp = do
  result <- decodeFileEither fp
  return $ case result of
    Left err                  -> Left (show err)
    Right (RulesetYaml es ss) ->
      (,) <$> traverse (resolveOrError resolveERule) es
          <*> traverse (resolveOrError resolveSRule) ss
  where
    resolveOrError f rs@(RuleSpec n _) =
      maybe (Left ("Unknown rule: " ++ n)) Right (f rs)

type Cost = (Int, Int)

editDistance :: String -> String -> Cost
editDistance xs ys = table ! (m, n)
  where
    m = length xs
    n = length ys

    table :: Array (Int, Int) Cost
    table = array ((0,0),(m,n))
      [ ((i,j), value i j)
      | i <- [0..m], j <- [0..n]
      ]

    value 0 j = (j, 0)   -- j insertions
    value i 0 = (i, 0)   -- i deletions
    value i j =
      minimum
        [ add (1, 0) (table ! (i-1, j))     -- deletion
        , add (1, 0) (table ! (i, j-1))     -- insertion
        , add substCost (table ! (i-1, j-1))  -- substitution
        ]
      where
        a = xs !! (i-1)
        b = ys !! (j-1)

        substCost
          | a == b = (0, 0)
          | toLower a == toLower b = (0, 1)
          | otherwise = (1, 0)

    add (x1, y1) (x2, y2) = (x1 + x2, y1 + y2)

