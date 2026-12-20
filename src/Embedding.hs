{-# OPTIONS_GHC "-Wno-orphans" #-}

-- | Запись программ мини-языка средствами Haskell и стандартная библиотека.
module Embedding where

import Syntax
import Data.Proxy
import GHC.OverloadedLabels
import GHC.TypeLits

unit :: Expr
unit = Unit

c :: Int -> Expr
c = Const

v :: Name -> Expr
v = Var

infixl 6 .+
infixl 6 .-
infixl 7 .*
infixl 7 ./
infix 4 .<
infix 4 .<=
infix 4 .==

(.+), (.-), (.*), (./), (.<), (.<=), (.==) :: Expr -> Expr -> Expr
(.+) = BinOp Plus
(.-) = BinOp Minus
(.*) = BinOp Mult
(./) = BinOp Div
(.<) = BinOp Less
(.<=) = BinOp LessEq
(.==) = BinOp Equal

instance Num Expr where
  (+) = BinOp Plus
  (-) = BinOp Minus
  (*) = BinOp Mult
  negate e = Const (-1) * e
  abs = error "abs is not defined for Expr"
  signum = error "signum is not defined for Expr"
  fromInteger = Const . fromInteger

instance {-# OVERLAPPING #-} KnownSymbol name => IsLabel name String where
  fromLabel = symbolVal $ Proxy @name

instance {-# OVERLAPPING #-} KnownSymbol name => IsLabel name [String] where
  fromLabel = [fromLabel @name]

instance {-# OVERLAPPING #-} KnownSymbol name => IsLabel name Expr where
  fromLabel = Var $ fromLabel @name

instance {-# OVERLAPPING #-} KnownSymbol name => IsLabel name Pattern where
  fromLabel = VarPat $ fromLabel @name

lam :: [Name] -> Expr -> Expr
lam = Lam

infixl 9 @
(@) :: Expr -> [Expr] -> Expr
(@) = App

new :: Ctor -> [Expr] -> Expr
new = New

pc :: Int -> Pattern
pc = ConstPat

pv :: Name -> Pattern
pv = VarPat

ctor :: Ctor -> [Pattern] -> Pattern
ctor = CtorPat

branch :: Pattern -> Expr -> Branch
branch = Branch

match :: Expr -> [Branch] -> Expr
match = Match

if_ :: Expr -> Expr -> Expr -> Expr
if_ c t e = match c
  [ branch (ctor "True" []) t
  , branch (ctor "False" []) e
  ]

val :: Name -> Expr -> Expr -> Expr
val = LetIn

infixr 1 .:

class Seq l where
  (.:) :: l -> Expr -> Expr

instance Seq (Expr -> Expr) where
  (.:) = ($)

instance Seq Expr where
  (.:) = LetIn "_"

handle :: Expr -> [Op] -> Expr -> Expr
handle ret ops = HandleIn (Handler ret ops)

op :: OpName -> Expr -> Op
op = Op

perform :: OpName -> [Expr] -> Expr
perform = Perform


-- Стандартная библиотека мини-языка.

true, false :: Expr
true = new #True []
false = new #False []

nil :: Expr
nil = new #Nil []

cons :: Expr -> Expr -> Expr
cons h t = new #Cons [h, t]

pair :: Expr -> Expr -> Expr
pair x y = new #Pair [x, y]

fst_, snd_ :: Expr -> Expr
fst_ p = match p [branch (ctor #Pair [#x, #_]) #x]
snd_ p = match p [branch (ctor #Pair [#_, #y]) #y]

-- Комбинатор Z для функций одного аргумента.
fix :: Expr
fix = lam #f $ step @ [step]
  where
    step = lam #x $ #f @ [lam #y $ #x @ [#x] @ [#y]]

concat_ :: Expr -> Expr -> Expr
concat_ xs ys = append @ [xs] @ [ys]
  where
    append = fix @ [lam #rec $ lam #xs $ lam #ys $
      match #xs
        [ branch (ctor #Nil []) #ys
        , branch (ctor #Cons [#h, #t]) $ cons #h (#rec @ [#t] @ [#ys])
        ]]
