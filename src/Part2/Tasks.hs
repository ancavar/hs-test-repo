module Part2.Tasks where

data BinaryOp = Plus | Minus | Times deriving (Show, Eq)

data Term
  = IntConstant {intValue :: Int} -- числовая константа
  | Variable {varName :: String} -- переменная
  | BinaryTerm {op :: BinaryOp, lhv :: Term, rhv :: Term} -- бинарная операция
  deriving (Show, Eq)

-- Для бинарных операций необходима не только реализация, но и адекватные
-- ассоциативность и приоритет
(|+|) :: Term -> Term -> Term
(|+|) = BinaryTerm Plus

(|-|) :: Term -> Term -> Term
(|-|) = BinaryTerm Minus

(|*|) :: Term -> Term -> Term
(|*|) = BinaryTerm Times

infixl 6 |+|, |-|

infixl 7 |*|

-- Заменить переменную `varName` на `replacement`
-- во всём выражении `expression`
replaceVar :: String -> Term -> Term -> Term
replaceVar varName replacement expression
  | Variable s <- expression, s == varName = replacement
  | BinaryTerm op lhv rhv <- expression = BinaryTerm op (replaceVar varName replacement lhv) (replaceVar varName replacement rhv)
  | otherwise = expression

-- Посчитать значение выражения `Term`
-- если оно состоит только из констант
eval :: Term -> Term
eval term@(BinaryTerm op lhv rhv) =
  case (eval lhv, eval rhv) of
    (IntConstant x, IntConstant y) -> IntConstant (apply op x y)
    _ -> term
  where
    apply Plus = (+)
    apply Minus = (-)
    apply Times = (*)
eval term = term
