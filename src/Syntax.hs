-- | Абстрактный синтаксис мини-языка.
module Syntax where

import Data.List qualified as List
import Utils

-- | Перечень бинарных операций.
data BinOp = Plus | Minus | Mult | Div | Less | LessEq | Equal
  deriving stock Eq

instance Show BinOp where
  show = \case
    Plus -> "+"
    Minus -> "-"
    Mult -> "*"
    Div -> "/"
    Less -> "<"
    LessEq -> "<="
    Equal -> "=="

-- | Имена переменных.
type Name = String

-- | Имена эффект-операций.
type OpName = String

-- | Имя конструктора.
type Ctor = String

-- | Деревья выражений.
data Expr
  = Unit
  | Const Int
  | Var Name
  | BinOp BinOp Expr Expr
  | Lam [Name] Expr
  | App Expr [Expr]
  | New Ctor [Expr]
  | Match Expr [Branch]
  | LetIn Name Expr Expr
  | HandleIn Handler Expr
  | Perform OpName [Expr]
  deriving stock Eq

instance Show Expr where
  show = \case
    Unit -> "Unit"
    Const value -> show value
    Var name -> name
    BinOp op l r -> inParens $ show l <> " " <> show op <> " " <> show r
    Lam params body -> inParens $ "\\" <> showParams params <> " " <> show body
    App f args -> inParens $ show f <> showArgs args
    New ctor args -> ctor <> showArgs args
    Match scrutenee branches ->
      "match " <> show scrutenee <>
      " {\n" <> List.intercalate "\n" (map show branches) <> "\n}"
    LetIn name expr scope
      | name == "_" -> show expr <> "\n" <> show scope
      | otherwise -> "let " <> name <> " = " <> show expr <> "\n" <> show scope
    HandleIn handler scope -> inParens $
      "handle " <> show handler <> "\n" <> show scope
    Perform opName args -> inParens $
      "perform " <> opName <> showArgs args

-- | Ветка паттерн-матчинга.
data Branch = Branch Pattern Expr
  deriving stock Eq

instance Show Branch where
  show (Branch pat body) = "case " <> show pat <> " -> " <> show body

-- | Паттерны.
data Pattern
  = ConstPat Int
  | VarPat Name
  | CtorPat Ctor [Pattern]
  deriving stock Eq

instance Show Pattern where
  show = \case
    ConstPat n -> show n
    VarPat name -> name
    CtorPat name pats -> name <> "(" <> List.intercalate ", " (map show pats) <> ")"

-- | Ветвь return принимает результат тела. За ней идут ветви операций.
data Handler = Handler Expr [Op]
  deriving stock Eq

instance Show Handler where
  show (Handler ret ops) =
    "{\n" <>
    "return = " <> show ret <> "\n" <>
    List.intercalate "\n" (map show ops) <>
    "}\n"

-- | Последний параметр лямбды в ветви операции — продолжение.
data Op = Op OpName Expr
  deriving stock Eq

instance Show Op where
  show (Op opName body) =
    "op " <> opName <> " = " <> show body
