module Part2.Tasks where

-- import Util(notImplementedYet)

data BinaryOp = Plus | Minus | Times deriving (Show, Eq)

data Term = IntConstant { intValue :: Int }          -- числовая константа
          | Variable    { varName :: String }        -- переменная
          | BinaryTerm  { op :: BinaryOp, lhv :: Term, rhv :: Term } -- бинарная операция
             deriving(Show,Eq)

-- Для бинарных операций необходима не только реализация, но и адекватные
-- ассоциативность и приоритет
infixl 6 |+|, |-|
infixl 7 |*|

(|+|) :: Term -> Term -> Term
a |+| b = BinaryTerm Plus a b
(|-|) :: Term -> Term -> Term
a |-| b = BinaryTerm Minus a b
(|*|) :: Term -> Term -> Term
a |*| b = BinaryTerm Times a b

-- Заменить переменную `varName` на `replacement`
-- во всём выражении `expression`
replaceVar :: String -> Term -> Term -> Term
replaceVar _ _ (IntConstant n) = IntConstant n
replaceVar x t (Variable y)
  | x == y = t
  | otherwise = Variable y
replaceVar x t (BinaryTerm f a b) =
  BinaryTerm f (replaceVar x t a) (replaceVar x t b)

-- Посчитать значение выражения `Term`
-- если оно состоит только из констант
evaluate :: Term -> Term
evaluate (BinaryTerm f a b) =
  case (evaluate a, evaluate b) of
    (IntConstant x, IntConstant y) -> IntConstant (calc f x y)
    _ -> BinaryTerm f a b
  where
    calc Plus x y = x + y
    calc Minus x y = x - y
    calc Times x y = x * y
evaluate t = t
