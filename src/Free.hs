{-# LANGUAGE UndecidableInstances #-}

-- | Дерево программы. Pure и Impure отвечают Res и Op на слайдах.
module Free where

import Control.Monad (ap)
import MetaUtils (todo)

data Free f a = Pure a | Impure (f (Free f a))

deriving stock instance (Eq a, Eq (f (Free f a))) => Eq (Free f a)

deriving stock instance (Show a, Show (f (Free f a))) => Show (Free f a)

predictTree :: Int -> Int -> Free [] Int
predictTree = todo "predictTree"

instance Functor f => Functor (Free f) where
  fmap = todo "fmap"

instance Functor f => Applicative (Free f) where
  pure = todo "pure"
  (<*>) = todo "<*>"

instance Functor f => Monad (Free f) where
  (>>=) = todo ">>="

send :: Functor f => f a -> Free f a
send = todo "send"


-- Сложение сигнатур. L выбирает первую, R — все остальные.
infixr 5 :+:

data (f :+: g) a = L (f a) | R (g a)
  deriving stock (Functor, Eq, Show)

data Empty a

instance Functor Empty where
  fmap _ op = case op of {}

runPure :: Free Empty a -> a
runPure = \case
  Pure x -> x
  Impure op -> case op of {}

-- Добавляет слева ещё одну сигнатуру ко всему дереву.
liftF :: Functor fs => Free fs a -> Free (f :+: fs) a
liftF = \case
  Pure x -> Pure x
  Impure op -> Impure (R (fmap liftF op))

data Reader env k = Ask () (env -> k)
  deriving stock Functor

ask :: Free (Reader env :+: fs) env
ask = Impure (L (Ask () Pure))

-- Готовый пример. На чужой операции остаётся узел дерева.
-- Читатель продолжит работу после ответа следующего интерпретатора.
runReader :: Functor fs => Free (Reader env :+: fs) a -> env -> Free fs a
runReader tree env = case tree of
  Pure x -> Pure x
  Impure (L (Ask () k)) -> runReader (k env) env
  Impure (R other) -> Impure (fmap (`runReader` env) other)

data State s k
  = Get () (s -> k)
  | Put s (() -> k)
  deriving stock Functor

get :: Free (State s :+: fs) s
get = Impure (L (Get () Pure))

put :: s -> Free (State s :+: fs) ()
put s = Impure (L (Put s Pure))

runState :: Functor fs => Free (State s :+: fs) a -> s -> Free fs (a, s)
runState = todo "runState"


newtype Exception e k = Throw e
  deriving stock Functor

throw :: e -> Free (Exception e :+: fs) a
throw e = Impure (L (Throw e))

-- Один клиент для двух порядков сигнатур. Последняя запись после throw
-- нужна, чтобы можно было проверить, где оборвалось вычисление.
failing :: Monad m => (Int -> m ()) -> (String -> m ()) -> m ()
failing write abort = do
  write 1
  abort "error"
  write 2

runException :: Functor fs => Free (Exception e :+: fs) a -> Free fs (Either e a)
runException = todo "runException"

stateFirst :: Int -> Either String ((), Int)
stateFirst = todo "stateFirst"

exceptionFirst :: Int -> (Either String (), Int)
exceptionFirst = todo "exceptionFirst"


newtype Choice k = Choice (Bool -> k)
  deriving stock Functor

choice :: Free (Choice :+: fs) Bool
choice = Impure (L (Choice Pure))

-- Тот же эксперимент, что у branching в Programs.
bump :: Monad m => m Bool -> m Int -> (Int -> m ()) -> m Int
bump choose readCell writeCell = do
  b <- choose
  n <- readCell
  writeCell (n + if b then 1 else 10)
  readCell

runChoice :: Functor fs => Free (Choice :+: fs) a -> Free fs [a]
runChoice = todo "runChoice"

localState :: Int -> [(Int, Int)]
localState = todo "localState"

sharedState :: Int -> ([Int], Int)
sharedState = todo "sharedState"


-- Data types à la carte. Вложение сигнатур в сумму и проекция из неё.

infix 4 :<:

class (Functor sub, Functor sup) => sub :<: sup where
  inject :: sub a -> sup a
  project :: sup a -> Maybe (sub a)

instance Functor f => f :<: f where
  inject = todo "inject"
  project = todo "project"

instance {-# OVERLAPPING #-} (Functor f, Functor g) => f :<: (f :+: g) where
  inject = todo "inject"
  project = todo "project"

instance (Functor g, f :<: h) => f :<: (g :+: h) where
  inject = todo "inject"
  project = todo "project"

getC :: State s :<: fs => Free fs s
getC = todo "getC"

putC :: State s :<: fs => s -> Free fs ()
putC = todo "putC"

choiceC :: Choice :<: fs => Free fs Bool
choiceC = todo "choiceC"

counter :: (State Int :<: fs, Choice :<: fs) => Free fs Int
counter = todo "counter"

localCounter :: Int -> [(Int, Int)]
localCounter s = runPure $ runChoice $ runState counter s

sharedCounter :: Int -> ([Int], Int)
sharedCounter s = runPure $ runState (runChoice counter) s
