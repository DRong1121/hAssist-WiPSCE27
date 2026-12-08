module Simplify (parseSimple) where

import AST
import Language.Python.Version3.Parser
import qualified Language.Python.Common.AST as L
import Language.Python.Common.AST hiding (Expr, Print, Var, Call, Tuple, Xor, And, Or, Not, Conditional, While, LessThan, GreaterThan, GreaterThanEquals, LessThanEquals, NotEquals, Break, Continue)

parseSimple file k =
  do c <- readFile file
     case parseModule c file of
       Left err             -> print err
       Right (Module sl, _) -> k (Block (map toSimpleS sl))


-- Conversion from language-python AST to simple AST

toSimpleS :: Show a => L.Statement a -> Stmt l
toSimpleS (Assign { assign_to = [L.Var {var_ident = Ident {ident_string = x}}]
                  , assign_expr = e})
  = x := toSimpleE e
toSimpleS (Assign { assign_to = [Paren { paren_expr = L.Var {var_ident = Ident {ident_string = x}}}]
                  , assign_expr = e})
  = x := toSimpleE e
toSimpleS (AnnotatedAssign {ann_assign_annotation = e2, ann_assign_to = e1})
  = AnnAssign (toSimpleE e1) (toSimpleE e2)
toSimpleS (StmtExpr {stmt_expr = e })
  = Expr (toSimpleE e)
toSimpleS (L.Conditional {cond_guards = guards, cond_else = els})
  = Conditional [(toSimpleE e, toSimpleSuite s) | (e, s) <- guards]
                (case els of [] -> Nothing
                             _  -> Just (toSimpleSuite els))
toSimpleS (L.While {while_cond = c, while_body = body})
  = While (toSimpleE c) (toSimpleSuite body)
toSimpleS (L.Break {})
  = Break
toSimpleS (L.Continue {})
  = Continue
toSimpleS (AugmentedAssign { aug_assign_to   = L.Var {var_ident = Ident {ident_string = x}}
                            , aug_assign_op   = PlusAssign {}
                            , aug_assign_expr = e })
  = x := Add (Var x) (toSimpleE e)
toSimpleS (AugmentedAssign { aug_assign_to   = L.Var {var_ident = Ident {ident_string = x}}
                            , aug_assign_op   = MinusAssign {}
                            , aug_assign_expr = e })
  = x := Sub (Var x) (toSimpleE e)
toSimpleS s = error ("toSimpleS: Unsupported feature: " ++ show s)


toSimpleSuite :: Show a => L.Suite a -> Stmt l
toSimpleSuite ss = case map toSimpleS ss of
  [s] -> s
  xs  -> Block xs


toSimpleArgE :: Show a => L.Argument a -> Expr l
toSimpleArgE (ArgExpr {arg_expr = e}) = toSimpleE e
toSimpleArgE a = error ("toSimpleArgE: Unsupported feature: " ++ show a)


toSimpleE :: Show a => L.Expr a -> Expr l
toSimpleE (L.Tuple {tuple_exprs = es})
  = Tuple (map toSimpleE es)
toSimpleE (Strings {strings_strings = l}) 
  = SLit (concat (map pruneString l))
toSimpleE (L.Call {call_fun = L.Var {var_ident = Ident {ident_string = f}}, call_args = args})
  = Call (FunId f) (map toSimpleArgE args)
toSimpleE (L.Call {call_fun = Paren {paren_expr = L.Var {var_ident = Ident {ident_string = f}}}, call_args = args})
  = Call (FunId f) (map toSimpleArgE args)
toSimpleE (BinaryOp {operator = Multiply {} ,left_op_arg = e1 , right_op_arg = e2})
  = Mul (toSimpleE e1) (toSimpleE e2)
toSimpleE (BinaryOp {operator = Plus {} ,left_op_arg = e1 , right_op_arg = e2})
  = Add (toSimpleE e1) (toSimpleE e2)
toSimpleE (BinaryOp {operator = Minus {} ,left_op_arg = e1 , right_op_arg = e2})
  = Sub (toSimpleE e1) (toSimpleE e2)
toSimpleE (BinaryOp {operator = Divide {} ,left_op_arg = e1 , right_op_arg = e2})
  = Div (toSimpleE e1) (toSimpleE e2)
toSimpleE (BinaryOp {operator = FloorDivide{} ,left_op_arg = e1 , right_op_arg = e2})
  = FDiv (toSimpleE e1) (toSimpleE e2)
toSimpleE (BinaryOp {operator = Exponent{} ,left_op_arg = e1 , right_op_arg = e2})
  = Exp (toSimpleE e1) (toSimpleE e2)
toSimpleE (BinaryOp {operator = Equality {} ,left_op_arg = e1 , right_op_arg = e2})
  = Equ (toSimpleE e1) (toSimpleE e2)
toSimpleE (BinaryOp {operator = L.LessThan {} ,left_op_arg = e1 , right_op_arg = e2})
  = LessThan (toSimpleE e1) (toSimpleE e2)
toSimpleE (BinaryOp {operator = L.GreaterThan {} ,left_op_arg = e1 , right_op_arg = e2})
  = GreaterThan (toSimpleE e1) (toSimpleE e2)
toSimpleE (BinaryOp {operator = L.GreaterThanEquals {} ,left_op_arg = e1 , right_op_arg = e2})
  = GreaterThanEquals (toSimpleE e1) (toSimpleE e2)
toSimpleE (BinaryOp {operator = L.LessThanEquals {} ,left_op_arg = e1 , right_op_arg = e2})
  = LessThanEquals (toSimpleE e1) (toSimpleE e2)
toSimpleE (BinaryOp {operator = L.NotEquals {} ,left_op_arg = e1 , right_op_arg = e2})
  = NotEquals (toSimpleE e1) (toSimpleE e2)
toSimpleE (BinaryOp {operator = L.Xor {} ,left_op_arg = e1 , right_op_arg = e2})
  = Xor (toSimpleE e1) (toSimpleE e2)
toSimpleE (BinaryOp {operator = BinaryAnd {} ,left_op_arg = e1 , right_op_arg = e2})
  = BAnd (toSimpleE e1) (toSimpleE e2)
toSimpleE (BinaryOp {operator = L.And {} ,left_op_arg = e1 , right_op_arg = e2})
  = And (toSimpleE e1) (toSimpleE e2)
toSimpleE (BinaryOp {operator = L.Or {} ,left_op_arg = e1 , right_op_arg = e2})
  = Or (toSimpleE e1) (toSimpleE e2)
toSimpleE (BinaryOp {operator = L.Modulo {} ,left_op_arg = e1 , right_op_arg = e2})
  = Mod (toSimpleE e1) (toSimpleE e2)
toSimpleE (UnaryOp {operator = Plus {}, op_arg = e})
  = UPlus (toSimpleE e)
toSimpleE (UnaryOp {operator = L.Minus {}, op_arg = e})
  = UMinus (toSimpleE e)
toSimpleE (UnaryOp {operator = L.Not {}, op_arg = e})
  = Not (toSimpleE e)
toSimpleE (L.Var {var_ident = Ident {ident_string = x}})
  = Var x
toSimpleE (Paren {paren_expr = e})
  = toSimpleE e
toSimpleE (Int {int_value = n})
  = Lit (fromInteger n)
toSimpleE (Float {float_value = f})
  = FLit (fromRational (toRational f))
toSimpleE (None {})
  = NoneLit
toSimpleE (Dot {dot_expr = e ,dot_attribute = Ident {ident_string = f}})
  = Field (toSimpleE e) f
toSimpleE e = error ("toSimpleE: Unsupported feature: " ++ show e)

pruneString = tail . init
