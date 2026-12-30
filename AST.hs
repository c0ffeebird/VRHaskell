module AST
    ( Program(..)
    , Function(..)
    , Parameter(..)
    , Type(..)
    , Expr(..)
    ) where

data Program = Program Function
    deriving (Show, Eq)

data Function = Function String [Parameter] Type Expr
    deriving (Show, Eq)

data Parameter = Parameter String
    deriving (Show, Eq)

data Type
    = UIntType Int
    | SIntType Int
    | BoolType
    | FunctionType Type Type
    deriving (Show, Eq)

data Expr
    = Var String
    | IntLiteral Integer
    | BoolLiteral Bool

    | Add Expr Expr
    | Sub Expr Expr
    | Mul Expr Expr
    | Div Expr Expr
    | Mod Expr Expr
    | Inc Expr
    | Dec Expr
    | Neg Expr
    | Adc Expr Expr Expr
    | Sbc Expr Expr Expr

    | And Expr Expr
    | Or Expr Expr
    | Xor Expr Expr
    | Not Expr
    | Nand Expr Expr
    | Nor Expr Expr
    | Xnor Expr Expr

    | Equal Expr Expr
    | NotEqual Expr Expr
    | Less Expr Expr
    | Greater Expr Expr
    | LessEqual Expr Expr
    | GreaterEqual Expr Expr

    | ShiftLeft Expr Expr
    | ShiftRight Expr Expr
    | ShiftRightArithmetic Expr Expr
    | RotateLeft Expr Expr
    | RotateRight Expr Expr

    | BoolAnd Expr Expr
    | BoolOr Expr Expr
    | BoolNot Expr
    | If Expr Expr Expr

    | Let String Expr Expr
    deriving (Show, Eq)
