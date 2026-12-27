module Part2.Tasks where

data BinaryOp = Plus | Minus | Times deriving (Show, Eq)

data Term = IntConstant { intValue :: Int }
          | Variable { varName :: String }
          | BinaryTerm { op :: BinaryOp, lhv :: Term, rhv :: Term }
          deriving (Show, Eq)

infixl 6 |+|, |-|
infixl 7 |*|

(|+|) :: Term -> Term -> Term
(|+|) = BinaryTerm Plus

(|-|) :: Term -> Term -> Term
(|-|) = BinaryTerm Minus

(|*|) :: Term -> Term -> Term
(|*|) = BinaryTerm Times

replaceVar :: String -> Term -> Term -> Term
replaceVar name replacement expression = case expression of
    Variable name' | name == name' -> replacement
    BinaryTerm operation left right -> BinaryTerm operation
        (replaceVar name replacement left) (replaceVar name replacement right)
    _ -> expression

evaluate :: Term -> Term
evaluate (BinaryTerm operation left right) =
    case (evaluate left, evaluate right) of
        (IntConstant x, IntConstant y) -> IntConstant (apply operation x y)
        (left', right') -> BinaryTerm operation left' right'
    where
        apply Plus = (+)
        apply Minus = (-)
        apply Times = (*)
evaluate term = term
