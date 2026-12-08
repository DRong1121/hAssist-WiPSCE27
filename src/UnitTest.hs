{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE OverloadedStrings #-}
module UnitTest (unitTest, unitTestWith, Trace, parseTests) where

import qualified Debug.Trace as T


import Control.Monad.State
import Control.Monad.Reader
import Control.Monad.Except
import ListT (ListT, toList)
import qualified Control.Applicative as A
import Data.List (intercalate)
import Data.Yaml (decodeFileEither, FromJSON(..), withObject, (.:), (.:?), Object)
import qualified Data.Text as T
import Text.Read (readMaybe)
import AST
import Rewrite (RuleName(..), ruleCost)

import Data.Bits (xor, (.&.))

import Prelude hiding (log)

data UnitTest = UT { inputs :: [String], outputs :: [String] }
  deriving Show

newtype InfoYaml = InfoYaml [UnitTest]

instance FromJSON InfoYaml where
  parseJSON = withObject "root" $ \root -> do
    (content   :: Object)     <- root .: "content"
    (exercise  :: Object)     <- content .: "ProgrammingExercise"
    (test      :: Object)     <- exercise .: "test"
    (groups    :: Object)     <- test .: "Groups"
    (groupList :: [Object])   <- groups .: "groups"
    (allTests  :: [UnitTest]) <- concat <$> mapM (.: (T.pack "tests")) groupList
    return (InfoYaml allTests)

instance FromJSON UnitTest where
  parseJSON = withObject "test" $ \o -> do
    dataObj  <- o .: "data"
    ioObj    <- dataObj .: "InputOutput"
    expected <- ioObj .: "expected"
    (output :: T.Text)       <- expected .: "output"
    (minput :: Maybe T.Text) <- ioObj   .:? "input"
    let outLines = filter (not . T.null) (map T.strip (T.lines output))
        inLines  = maybe [] (filter (not . T.null) . T.lines) minput
    return $ UT { inputs = map T.unpack inLines, outputs = map T.unpack outLines }

parseTests :: FilePath -> IO (Maybe [UnitTest])
parseTests fp = do
  result <- decodeFileEither fp
  return $ case result of
    Left _              -> Nothing
    Right (InfoYaml ts) -> Just ts


tests :: [[UnitTest]]
tests = [testsAss1,  testsAss2, testsAss3, testsAss4]

testsAss1 = [testAss1 5 3, testAss1 5 2, testAss1 1 6, testAss1 7 3]
testsAss2 = [testAss2 5 3, testAss2 5 2, testAss2 1 6, testAss2 7 3]
testsAss3 = [testAss3 15, testAss3 16, testAss3 20, testAss3 42]
testsAss4 = [testAss4 n | n <- [0, 1, 2, 3, 4, 1102, 11003]]

testAss1 :: Int -> Int -> UnitTest
testAss1 n m =
  UT { inputs = [show n, show m]
     , outputs = ["Wat is de lengte?", "Wat is de breedte?", "De oppervlakte is " ++ show (n * m)]
    }

testAss2 :: Int -> Int -> UnitTest
testAss2 n m =
  UT { inputs = [show n, show m]
     , outputs = ["Wat is de lengte?", "Wat is de breedte?", "De omtrek is " ++ show (2 * (n + m))]
    }

testAss3 :: Int -> UnitTest
testAss3 n =
  UT { inputs = [show n]
     , outputs = ["Hoe oud ben je?", "Je moet " ++ show (10 + div n 2) ++ " lengtes lopen."]
    } 

testAss4 :: Int -> UnitTest
testAss4 n =
  UT { inputs = [show n]
     , outputs = ["Geef een getal", if even n then "even" else "oneven"]
    }

data Value
  = VInt Int
  | VFloat Float
  | VString String
  | VBool Bool
  | VNone


data ISTate = ISTate {
  trace :: Trace,
  cost  :: Int,
  env :: [(VarId, Value)],
  test :: UnitTest,
  stack :: Int
}

data Signal = BreakSignal | ContinueSignal

type IM = 
  ExceptT Signal                   -- support for break and continue
    (ReaderT Int                   -- current loop iteration number
       (StateT ISTate              -- state of the interpreter
         (ListT                    -- non-determinism of choices
           (State (Maybe Int)))))  -- branch and bound: cost of best solution found so far

empty :: IM a
empty = lift A.empty

(<|>) :: IM a -> IM a -> IM a
p <|> q = join (lift (pure p A.<|> pure q))

push :: IM ()
push = do verbose "PUSH"
          s <- get
          put s { stack = stack s + 1 }

pop :: IM ()
pop = do 
         s <- get
         put s { stack = stack s - 1 }
         verbose "POP" 

redo :: IM ()
redo = verbose "REDO"

verbose :: String -> IM ()
verbose m = pure ()
-- verbose m = do s <- get
--                T.trace (replicate (4 * stack s) ' ' ++ m) $ pure ()

runIMs :: IM () -> [UnitTest] -> [Trace]
runIMs c ts = map (trace . snd) $ evalState (toList (runStateT (runReaderT (runExceptT' (go ts)) 0) (ISTate { trace = [], cost = 0, env = [], test = UT [] [], stack = 0}))) Nothing
 where
    go []      = updateBestCost
    go (t:ts)  = do s <- get
                    put s { env = [], test = t , stack = 0}
                    c
                    go ts

runExceptT' p = do r <- runExceptT p
                   case r of 
                     Left _  -> A.empty
                     Right x -> pure x

runIM :: IM () -> UnitTest -> [Trace]
runIM c t =
  map (trace . snd) $ evalState (toList (runStateT (runReaderT (runExceptT' c) 0) (ISTate { trace = [], cost = 0, env = [], test = t, stack = 0}))) Nothing

done :: IM ()
done = do s <- get
          case test s of
            UT [] [] -> pure ()
            _        -> empty

updateBestCost :: IM ()
updateBestCost =
  do s <- get
     lift (lift (lift (lift (put (Just (cost s))))))

input :: IM Value
input = do s <- get
           case inputs (test s) of
             []    -> empty
             (i:is) -> do put (s { test = (test s) { inputs = is } })
                          pure (VString i) 

output :: String -> IM ()
output "" = pure ()
output o  = do s <- get
               os <- go o (outputs (test s))
               put (s { test = (test s) { outputs = os } })
  where
    go o []       = empty
    go o (o':os)  = verbose ("comparing " ++ show o ++ " with " ++ show o') >> h o o' os

    h [] [] os  = pure os
    h [] o' os  = pure (o':os)
    h o []  os  = go o os
    h (c:cs) (d:ds) os
     | c == d    =  h cs ds os
     | otherwise = empty

store :: VarId -> Value -> IM ()
store x v = do s <- get
               put (s { env = (x,v) : env s })

retrieve :: VarId -> IM Value
retrieve x = do s <- get
                case lookup x (env s) of
                 Just v  -> pure v
                 Nothing -> empty 

log :: ((Int, RuleName), Bool) -> IM ()
log e@(k@(_, r), b) =
  do s <- get
     case lookup k (trace s) of
       Nothing ->
         do let newCost = cost s + (if b then 0 else ruleCost r)
            best <- lift (lift (lift (lift get)))
            case best of
              Just bestCost | newCost >= bestCost -> verbose "cost is worse" >> empty
              _             -> put (s { trace = e : trace s, cost = newCost })
       Just b' | b == b'   -> pure ()
               | otherwise -> empty

type Trace = [((Int, RuleName), Bool)]

stringify :: Value -> String
stringify (VInt n)    = show n
stringify (VString s) = s
stringify (VBool b)   = show b
stringify (VFloat f)  = show f
stringify VNone       = "None"

intify (VInt n)      = pure (VInt n)
intify (VFloat f)    = pure (VInt (floor f))
intify (VBool True)  = pure (VInt 1)
intify (VBool False) = pure (VInt 0)
intify (VString s)   = case readMaybe s of
                         Just n  -> pure (VInt n)
                         Nothing -> empty
intify VNone         = empty

floatify (VInt n)      = pure (VFloat (fromIntegral n))
floatify (VFloat f)    = pure (VFloat f)
floatify (VString s)   = case readMaybe s of
                           Just f  -> pure (VFloat f)
                           Nothing -> empty
floatify (VBool True)  = pure (VFloat 1)
floatify (VBool False) = pure (VFloat 0)
floatify VNone         = empty

interpretCall :: Fun RuleName -> [Expr RuleName] -> IM Value
interpretCall (FunId "str") es =
  case es of
    [e] -> do v <- interpretExpr e
              pure (VString (stringify v))
    _   -> empty
interpretCall (FunId "int") es =
  case es of
    [e] -> interpretExpr e >>= intify
    _   -> empty
interpretCall (FunId "float") es =
  case es of
    [e] -> interpretExpr e >>= floatify
    _   -> empty
interpretCall (FunId "input") es =
  case es of
    []  -> input
    [e] -> do v <- interpretExpr e
              output (stringify v)
              input
    _   -> empty
interpretCall (FunId "print") es =
  do vs <- mapM interpretExpr es
     output (intercalate " " (map stringify vs))
     pure VNone
interpretCall (FunId "$$id$$") es =
  case es of
    [e] -> interpretExpr e
    _   -> empty
interpretCall (FunId _) _ =
  empty
interpretCall (FChoose n l f1 f2) es =
  (do push
      log ((n, l), True)
      interpretCall f1 es
  )
  <|>
  (do redo
      log ((n, l), False)
      interpretCall f2 es
  )
  <|>
  (do pop
      empty
  )

interpretExpr :: Expr RuleName -> IM Value
interpretExpr (Add e1 e2) =
  do v1 <- interpretExpr e1
     v2 <- interpretExpr e2
     case (v1, v2) of
       (VInt x, VInt y)       -> pure (VInt (x + y))
       (VFloat x, VFloat y)   -> pure (VFloat (x + y))
       (VInt x, VFloat y)     -> pure (VFloat (fromIntegral x + y))
       (VFloat x, VInt y)     -> pure (VFloat (x + fromIntegral y))
       (VString x, VString y) -> pure (VString (x ++ y))
       _                      -> empty
interpretExpr (Mul e1 e2) =
  do v1 <- interpretExpr e1
     v2 <- interpretExpr e2
     case (v1, v2) of
       (VInt x, VInt y)       -> pure (VInt (x * y))
       (VFloat x, VFloat y)   -> pure (VFloat (x * y))
       (VInt x, VFloat y)     -> pure (VFloat (fromIntegral x * y))
       (VFloat x, VInt y)     -> pure (VFloat (x * fromIntegral y))
       _                      -> empty
interpretExpr (Sub e1 e2) =
  do v1 <- interpretExpr e1
     v2 <- interpretExpr e2
     case (v1, v2) of
       (VInt x, VInt y)       -> pure (VInt (x - y))
       (VFloat x, VFloat y)   -> pure (VFloat (x - y))
       (VInt x, VFloat y)     -> pure (VFloat (fromIntegral x - y))
       (VFloat x, VInt y)     -> pure (VFloat (x - fromIntegral y))
       _                      -> empty
interpretExpr (FDiv e1 e2) =
  do v1 <- interpretExpr e1
     v2 <- interpretExpr e2
     case (v1, v2) of
       (VInt x, VInt y)       -> pure (VInt (div x y))
       _                      -> empty
interpretExpr (Mod e1 e2) =
  do v1 <- interpretExpr e1
     v2 <- interpretExpr e2
     case (v1, v2) of
       (VInt x, VInt y)       -> pure (VInt (mod x y))
       _                      -> empty
interpretExpr (Div e1 e2) =
  do v1 <- interpretExpr e1
     v2 <- interpretExpr e2
     case (v1, v2) of
       (VInt x, VInt y)       -> pure (VFloat (fromIntegral x / fromIntegral y))
       (VFloat x, VFloat y)   -> pure (VFloat (x / y))
       (VFloat x, VInt y)     -> pure (VFloat (x / fromIntegral y))
       (VInt x, VFloat y)     -> pure (VFloat (fromIntegral x / y))
       _                      -> empty
interpretExpr (Exp e1 e2) =
  do v1 <- interpretExpr e1
     v2 <- interpretExpr e2
     case (v1, v2) of
       (VInt x, VInt y)       -> pure (VInt (x^y))
       (VFloat x, VInt y)     -> pure (VFloat (x^y))
       (VInt x, VFloat y)     -> pure (VFloat (fromIntegral x ** y))
       (VFloat x, VFloat y)   -> pure (VFloat (x**y))
       _                      -> empty
interpretExpr (And e1 e2) =
  do v1 <- interpretExpr e1
     case v1 of
       VBool False -> pure (VBool False)
       VBool True  -> do v2 <- interpretExpr e2
                         case v2 of
                           VBool b -> pure (VBool b)
                           _       -> empty
       _           -> empty
interpretExpr (Or e1 e2) =
  do v1 <- interpretExpr e1
     case v1 of
       VBool True  -> pure (VBool True)
       VBool False -> do v2 <- interpretExpr e2
                         case v2 of
                           VBool b -> pure (VBool b)
                           _       -> empty
       _           -> empty
interpretExpr (Not e) =
  do v <- interpretExpr e
     case v of
       VBool b -> pure (VBool (not b))
       _       -> empty
interpretExpr (Xor e1 e2) =
  do v1 <- interpretExpr e1
     v2 <- interpretExpr e2
     case (v1, v2) of
       (VInt x, VInt y)       -> pure (VInt (xor x y))
       _                      -> empty
interpretExpr (BAnd e1 e2) =
  do v1 <- interpretExpr e1
     v2 <- interpretExpr e2
     case (v1, v2) of
       (VInt x, VInt y)       -> pure (VInt (x .&. y))
       _                      -> empty
interpretExpr (Equ e1 e2) =
  do v1 <- interpretExpr e1
     v2 <- interpretExpr e2
     case (v1, v2) of
       (VInt x, VInt y)       -> pure (VBool (x == y))
       (VFloat x, VFloat y)   -> pure (VBool (x == y))
       (VBool x, VBool y)     -> pure (VBool (x == y))
       (VString x, VString y) -> pure (VBool (x == y))
       (VNone, VNone)         -> pure (VBool True)
       _                      -> empty
interpretExpr (NotEquals e1 e2) =
  do v1 <- interpretExpr e1
     v2 <- interpretExpr e2
     case (v1, v2) of
       (VInt x, VInt y)       -> pure (VBool (x /= y))
       (VFloat x, VFloat y)   -> pure (VBool (x /= y))
       (VBool x, VBool y)     -> pure (VBool (x /= y))
       (VString x, VString y) -> pure (VBool (x /= y))
       (VNone, VNone)         -> pure (VBool False)
       _                      -> empty
interpretExpr (LessThan e1 e2) =
  do v1 <- interpretExpr e1
     v2 <- interpretExpr e2
     case (v1, v2) of
       (VInt x, VInt y)       -> pure (VBool (x < y))
       (VFloat x, VFloat y)   -> pure (VBool (x < y))
       (VInt x, VFloat y)     -> pure (VBool (fromIntegral x < y))
       (VFloat x, VInt y)     -> pure (VBool (x < fromIntegral y))
       (VString x, VString y) -> pure (VBool (x < y))
       _                      -> empty
interpretExpr (GreaterThan e1 e2) =
  do v1 <- interpretExpr e1
     v2 <- interpretExpr e2
     case (v1, v2) of
       (VInt x, VInt y)       -> pure (VBool (x > y))
       (VFloat x, VFloat y)   -> pure (VBool (x > y))
       (VInt x, VFloat y)     -> pure (VBool (fromIntegral x > y))
       (VFloat x, VInt y)     -> pure (VBool (x > fromIntegral y))
       (VString x, VString y) -> pure (VBool (x > y))
       _                      -> empty
interpretExpr (GreaterThanEquals e1 e2) =
  do v1 <- interpretExpr e1
     v2 <- interpretExpr e2
     case (v1, v2) of
       (VInt x, VInt y)       -> pure (VBool (x >= y))
       (VFloat x, VFloat y)   -> pure (VBool (x >= y))
       (VInt x, VFloat y)     -> pure (VBool (fromIntegral x >= y))
       (VFloat x, VInt y)     -> pure (VBool (x >= fromIntegral y))
       (VString x, VString y) -> pure (VBool (x >= y))
       _                      -> empty
interpretExpr (LessThanEquals e1 e2) =
  do v1 <- interpretExpr e1
     v2 <- interpretExpr e2
     case (v1, v2) of
       (VInt x, VInt y)       -> pure (VBool (x <= y))
       (VFloat x, VFloat y)   -> pure (VBool (x <= y))
       (VInt x, VFloat y)     -> pure (VBool (fromIntegral x <= y))
       (VFloat x, VInt y)     -> pure (VBool (x <= fromIntegral y))
       (VString x, VString y) -> pure (VBool (x <= y))
       _                      -> empty
interpretExpr (UMinus e) =
  do v <- interpretExpr e
     case v of
       VInt x       -> pure (VInt (-x))
       VFloat x     -> pure (VFloat (-x))
       _            -> empty
interpretExpr (UPlus e) =
  do v <- interpretExpr e
     case v of
       VInt x       -> pure (VInt x)
       VFloat x     -> pure (VFloat x)
       _            -> empty
interpretExpr (Lit n) =
  pure (VInt n)
interpretExpr (FLit f) =
  pure (VFloat f)
interpretExpr (SLit n) =
  pure (VString n)
interpretExpr NoneLit =
  pure VNone
interpretExpr (Var x) =
  retrieve x
interpretExpr (Field _ _) = empty
interpretExpr (Tuple _)   = empty
interpretExpr (Call f es) =
  interpretCall f es
interpretExpr (EChoose n l e1 e2) =
  (do push
      log ((n, l), True)
      interpretExpr e1)
  <|>
  (do redo
      log ((n, l), False)
      interpretExpr e2)
  <|>
  (do pop
      empty)

interpretStmt :: Stmt RuleName -> IM ()
interpretStmt (Block ss)
  = mapM_ interpretStmt ss
interpretStmt (x := e) 
  = do v <- interpretExpr e
       store x v
interpretStmt (Expr e) 
  = do _ <- interpretExpr e
       pure ()
interpretStmt Pass
  = pure ()
interpretStmt (AnnAssign _ _)
  = empty
interpretStmt (Conditional guards elseBranch)
  = interpretGuards guards elseBranch
  where
    interpretGuards [] Nothing = pure ()
    interpretGuards [] (Just s) = interpretStmt s
    interpretGuards ((c,s):rest) els =
      do v <- interpretExpr c
         case v of
           VBool True  -> interpretStmt s
           VBool False -> interpretGuards rest els
           _           -> empty
interpretStmt (While c body)
  = loop 
  where
    loop = 
      do iters <- ask
         if iters >= 200
           then empty
           else do v <- interpretExpr c
                   case v of
                     VBool False -> pure ()
                     VBool True  -> 
                       local (+1) (
                         (interpretStmt body >> loop) `catchError` \ e -> case e of
                            BreakSignal    -> pure ()
                            ContinueSignal -> loop
                       )
                     _           -> empty
interpretStmt Break    = throwError BreakSignal
interpretStmt Continue = throwError ContinueSignal
interpretStmt (SChoose n l s1 s2)
  = (do push
        log ((n, l), True)
        interpretStmt s1
    )
    <|>
    (do redo
        log ((n, l), False)
        interpretStmt s2
    )
    <|>
    (do pop
        empty
    )

interpretProg :: Stmt RuleName -> IM ()
interpretProg p =
  do -- T.trace (show p) $ pure ()
     interpretStmt p
     done

unitTest :: Int -> Stmt RuleName -> [Trace]
unitTest ruleSet = unitTestWith (tests !! (ruleSet - 1))

unitTestWith :: [UnitTest] -> Stmt RuleName -> [Trace]
unitTestWith ts p = runIMs (interpretProg p) ts
