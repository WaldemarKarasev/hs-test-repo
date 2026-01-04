module Part2.Tasks where

import Util(notImplementedYet)
import Lambdas (replace)

data BinaryOp = Plus | Minus | Times deriving (Show, Eq)

data Term = IntConstant { intValue :: Int }          -- числовая константа
          | Variable    { varName :: String }        -- переменная
          | BinaryTerm  { op :: BinaryOp, lhv :: Term, rhv :: Term } -- бинарная операция
             deriving(Show,Eq)

-- Для бинарных операций необходима не только реализация, но и адекватные
-- ассоциативность и приоритет
infixl 7  |*|
infixl 6  |+|, |-|

(|+|) :: Term -> Term -> Term
(|+|) a b = BinaryTerm Plus a b

(|-|) :: Term -> Term -> Term
(|-|) a b = BinaryTerm Minus a b

(|*|) :: Term -> Term -> Term
(|*|) a b = BinaryTerm Times a b 


-- Заменить переменную `varName` на `replacement`
-- во всём выражении `expression`
replaceVar :: String -> Term -> Term -> Term
replaceVar varName replacement expression =
   case expression of 
   IntConstant _ -> expression
   Variable name -> 
      if name == varName
         then replacement
         else expression
   BinaryTerm op l r ->
      BinaryTerm op (replaceVar varName replacement l) (replaceVar varName replacement r)

-- Посчитать значение выражения `Term`
-- если оно состоит только из констант
evaluate :: Term -> Term
evaluate (IntConstant n) = IntConstant n 
evaluate (Variable v) = Variable v
evaluate (BinaryTerm op l r) = 
   case (op, l', r') of
      (Plus, IntConstant a, IntConstant b)  -> IntConstant (a + b)
      (Minus, IntConstant a, IntConstant b) -> IntConstant (a - b)
      (Times, IntConstant a, IntConstant b) -> IntConstant (a * b)
      _ -> BinaryTerm op l' r'
   where 
      l' = evaluate l
      r' = evaluate r
