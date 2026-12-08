{-# LANGUAGE ScopedTypeVariables #-}
import AST
import Rewrite (rewrite, rewriteWith, parseRuleset, runRW, RuleName(..), ruleNameStr, ruleAcronym)
import Translate (process)
import qualified Sketch as S

import UnitTest (unitTest, unitTestWith, parseTests)
import Simplify (parseSimple)

import Language.Python.Version3.Parser
import qualified Language.Python.Common.AST as L
import Language.Python.Common.AST hiding (Expr, Print, Var, Call, Tuple, Xor, And, Or, Not, Conditional, LessThan, GreaterThan, GreaterThanEquals, LessThanEquals, NotEquals)

import System.Environment
import Control.Monad (mapM_)
import Control.Monad.State (runStateT)
import Data.List (group, sort, sortOn)

import Debug.Trace

main :: IO ()
main = 
  do 
     args <- getArgs
     case args of
      
       ["--checkTest", file] ->
         do result <- parseTests file
            case result of
              Nothing -> putStrLn "Failed to parse test file."
              Just ts -> mapM_ print ts
       ["--checkRules", file] ->
         do result <- parseRuleset file
            case result of
              Left err -> putStrLn ("Failed to parse ruleset file: " ++ err)
              Right (erules, srules) ->
                do putStrLn "Expression rules:"
                   mapM_ (putStrLn . ("  " ++) . ruleAcronym . fst) erules
                   putStrLn "Statement rules:"
                   mapM_ (putStrLn . ("  " ++) . ruleAcronym . fst) srules
       ["--parseOnly", file] ->
         parseSimple file $ \ (sp :: Stmt RuleName) ->
           portray sp
       ["--testOnly", rs, file] ->
         parseSimple file $ \ sp ->
           do let ruleSet = read rs
              case unitTest ruleSet sp of
                []    -> putStrLn "Unit test(s) cannot be made to succeed."
                (_:_) -> putStrLn "Unit test(s) succeeded."
       ["--rewriteAndTestFile", rulesetFile, testFile, file] ->
         parseSimple file $ \ sp ->
           do putStrLn "Successfully parsed python file."
              mRuleset <- parseRuleset rulesetFile
              case mRuleset of
                Left err -> putStrLn ("Failed to parse ruleset file: " ++ err)
                Right (erules, srules) ->
                  do mTests <- parseTests testFile
                     case mTests of
                       Nothing -> putStrLn "Failed to parse test file."
                       Just ts ->
                         do (sp', _) <- runRW (rewriteWith erules srules sp)
                            case unitTestWith ts sp' of
                              []    -> putStrLn "Unit test(s) cannot be made to succeed."
                              allFixedChoices ->
                                 do putStrLn "Unit test(s) succeeded."
                                    let falseLabels = [l | ((_, l), False) <- last allFixedChoices, not (isAux l)]
                                        freq = map (\g -> (head g, length g)) . group . sort $ falseLabels
                                    mapM_ (\(l, n) -> putStrLn (ruleAcronym l ++ ": " ++ show n)) (reverse (sortOn snd freq))
       ["--rewriteAndTest", rs, file] ->
         parseSimple file $ \ sp ->
           do let ruleSet = read rs
              (sp', _) <- runRW (rewrite ruleSet sp)
              case unitTest ruleSet sp' of
                []    -> putStrLn "Unit test(s) cannot be made to succeed."
                (fixedChoices:_) ->
                   do putStrLn "Unit test(s) succeeded."
                      let falseLabels = [l | ((_, l), False) <- fixedChoices, not (isAux l)]
                          freq = map (\g -> (head g, length g)) . group . sort $ falseLabels
                      mapM_ (\(l, n) -> putStrLn (ruleAcronym l ++ ": " ++ show n)) (reverse (sortOn snd freq))
                      
       (rs:rfile:sfile:rest) ->
         parseSimple sfile $ \ sp ->
          parseSimple rfile $ \ rp ->
           do let ruleSet = read rs
              (sp', l) <- runRW (rewrite ruleSet sp)
              case rest of
                [] -> case unitTest ruleSet sp' of
                        [] -> putStrLn "Unit test(s) cannot be made to succeed."
                        (fixedChoices:_) -> print $ S.ppProgram $ process sp' l 
                                              (fmap (\((n,_),b) -> (n,b)) fixedChoices) rp
                _  -> portray sp' >> (print $ S.ppProgram $ process sp' l [] rp)
       _ -> putStrLn usage
  where
    usage = "Expected invocations: hAssist --parseOnly <python-file> | hAssist --testOnly <ruleset:1-3> <python-file> | hAssist --rewriteAndTest <ruleset:1-4> <python-file> | hAssist <ruleset:1-4> <modelsolution.py> <studentprogram.py>"
    isAux (RuleAux _) = True
    isAux _           = False

main1 :: IO ()
main1 = 
  do 
     args <- getArgs
     case args of
       [ruleset,rfile,sfile] ->
         parseSimple sfile $ \ sp ->
          parseSimple rfile $ \ rp ->
           do (sp', l) <- runRW (rewrite (read ruleset) sp)
              print $ S.ppProgram $ process sp' l [] rp
       _ -> putStrLn "Expected invocations: hAssist <ruleset:1-3> <modelsolution.py> <studentprogram.py>"


