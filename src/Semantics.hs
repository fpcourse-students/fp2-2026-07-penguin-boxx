-- | Каждый фрейм с отложенным выражением хранит его окружение.
-- Поэтому для представления продолжения достаточно стека фреймов.
module Semantics where

import Control.Monad (zipWithM)
import Data.Foldable (asum, fold)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Embedding
import MetaUtils (todo)
import Syntax
import Utils (showArgs)

type Env = Map Name Value

data Value
  = UnitValue
  | Number Int
  | Object Ctor [Value]
  | Closure Env [Name] Expr
  | Cont K
  deriving stock Eq

valueTrue, valueFalse :: Value
valueTrue = Object "True" []
valueFalse = Object "False" []

instance Show Value where
  show = \case
    UnitValue -> "unit"
    Number n -> show n
    Object name fields -> name <> showArgs fields
    Closure _ params body -> show (lam params body)
    Cont frames -> "continuation " <> show frames

-- | Кому передать аргументы после вычисления последнего из них.
data Call
  = Apply Value
  | Construct Ctor
  | Request OpName
  deriving stock (Eq, Show)

-- | Первый элемент списка — вершина стека.
type K = [Frame]

data Frame
  = BinOpL BinOp Expr Env
  | BinOpR BinOp Value
  | AppF [Expr] Env
  | Args Call [Value] [Expr] Env
  | MatchFrame [Branch] Env
  | LetFrame Name Expr Env
  | HandlerFrame Env Handler
  deriving stock (Eq, Show)

eval :: Expr -> Value
eval expr = evalExpr Map.empty expr []

evalExpr :: Env -> Expr -> K -> Value
evalExpr env expr k = case expr of
  Unit -> appK k UnitValue
  Const n -> appK k (Number n)
  Var name -> case Map.lookup name env of
    Just value -> appK k value
    Nothing -> error $ "Нет переменной " <> name
  BinOp op l r -> evalExpr env l (BinOpL op r env : k)
  Lam params body -> appK k (Closure env params body)
  App fun args -> evalExpr env fun (AppF args env : k)
  New ctor args -> evalArgs env (Construct ctor) [] args k
  Match obj branches -> evalExpr env obj (MatchFrame branches env : k)
  LetIn name rhs body -> evalExpr env rhs (LetFrame name body env : k)
  HandleIn handler body -> enterHandler env handler body k
  Perform name args -> evalArgs env (Request name) [] args k

appK :: K -> Value -> Value
appK k !value = case k of
  [] -> value
  BinOpL op r env : rest -> evalExpr env r (BinOpR op value : rest)
  BinOpR op l : rest -> appK rest (evalBinOp op l value)
  AppF args env : rest -> evalArgs env (Apply value) [] args rest
  Args call done pending env : rest -> evalArgs env call (value : done) pending rest
  MatchFrame branches env : rest -> case findBranch value branches of
    Just (bindings, body) -> evalExpr (bindings <> env) body rest
    Nothing -> error "Нет подходящей ветви match"
  LetFrame name body env : rest -> evalExpr (Map.insert name value env) body rest
  HandlerFrame env handler : rest -> returnFromHandler env handler value rest

-- | Аргументы вычисляются слева направо. Готовые собираем в обратном порядке.
evalArgs :: Env -> Call -> [Value] -> [Expr] -> K -> Value
evalArgs env call done pending k = case pending of
  next : rest -> evalExpr env next (Args call done rest env : k)
  [] -> case call of
    Apply fun -> apply fun (reverse done) k
    Construct ctor -> appK k (Object ctor (reverse done))
    Request name -> performOperation name (reverse done) k

apply :: Value -> [Value] -> K -> Value
apply fun args k = case (fun, args) of
  (Closure env names body, _)
    | length names == length args ->
        evalExpr (Map.fromList (zip names args) <> env) body k
  (Cont captured, [answer]) -> resumeContinuation captured answer k
  _ -> error $ "Некорректный вызов " <> show fun <> showArgs args

-- | Ветви хендлера в наших программах всегда записаны лямбдами.
applyBranch :: Env -> Expr -> [Value] -> K -> Value
applyBranch env branch args k = case branch of
  Lam names body -> apply (Closure env names body) args k
  _ -> error "Ветвь должна быть лямбдой"

-- | Ищет первый подходящий фрейм от вершины стека. Возвращает фреймы
-- выше него, результат распознавателя и фреймы ниже него.
splitWith :: (Frame -> Maybe a) -> K -> Maybe (K, a, K)
splitWith recognize = go []
  where
    go above = \case
      [] -> Nothing
      frame : below -> case recognize frame of
        Just x -> Just (reverse above, x, below)
        Nothing -> go (frame : above) below

findOp :: OpName -> Handler -> Maybe Expr
findOp name (Handler _ ops) = lookup name [(n, body) | Op n body <- ops]

doubleReader :: Int -> Handler
doubleReader n = Handler (lam #x #x)
  [ op #ask $ lam #k $ 2 * (#k @ [c n]) ]

silentLog :: Handler
silentLog = Handler (lam #x #x)
  [ op #emit $ lam [#msg, #k] $ #k @ [unit] ]

traceProgram :: Int -> Int -> Int -> Expr
traceProgram outer inner n =
  c outer + HandleIn (doubleReader n)
    (HandleIn silentLog (c inner + perform #ask []))

traceAsk :: Int -> Int -> Int -> (K, K, K, Int)
traceAsk = todo "traceAsk"

enterHandler :: Env -> Handler -> Expr -> K -> Value
enterHandler = todo "enterHandler"

returnFromHandler :: Env -> Handler -> Value -> K -> Value
returnFromHandler = todo "returnFromHandler"

performOperation :: OpName -> [Value] -> K -> Value
performOperation = todo "performOperation"

resumeContinuation :: K -> Value -> K -> Value
resumeContinuation = todo "resumeContinuation"


-- Вспомогательные определения базового языка.

evalBinOp :: BinOp -> Value -> Value -> Value
evalBinOp op l r = case (l, r) of
  (Number x, Number y) -> case op of
    Plus -> Number (x + y)
    Minus -> Number (x - y)
    Mult -> Number (x * y)
    Div -> Number (x `div` y)
    Less -> boolean (x < y)
    LessEq -> boolean (x <= y)
    Equal -> boolean (x == y)
  _ -> error "Ожидались два числа"
  where
    boolean b = if b then valueTrue else valueFalse

findBranch :: Value -> [Branch] -> Maybe (Env, Expr)
findBranch value = asum . map (\(Branch pat body) -> (, body) <$> matches value pat)

matches :: Value -> Pattern -> Maybe Env
matches value pat = case (value, pat) of
  (_, VarPat name) -> Just (Map.singleton name value)
  (Number n, ConstPat m) | n == m -> Just Map.empty
  (Object ctor xs, CtorPat name ps)
    | ctor == name && length xs == length ps -> fold <$> zipWithM matches xs ps
  _ -> Nothing
