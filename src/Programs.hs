-- | Программы для make repl. Все имена из этого модуля уже в области видимости.
module Programs where

import Embedding
import Free (Free, Reader, State, Empty, (:+:))
import Free qualified
import Handlers
import Syntax

-- Факториал в чистом фрагменте мини-языка.
fac :: Expr
fac = fix @ [lam #rec $ lam #n $
  if_ (#n .<= 1) 1 (#n * (#rec @ [#n - 1]))]

-- Два способа записать одну программу.
inLanguage :: Expr
inLanguage = withReader 3 $ withState 0 $
  put 7 .:
  val #d ask .:
  val #s get .:
  #s + #d

forwarded :: Free (State Int :+: Reader Int :+: Empty) Int
forwarded = do
  Free.put 7
  d <- Free.liftF Free.ask
  s <- Free.get
  pure (s + d)

viaTree :: (Int, Int)
viaTree = Free.runPure $ Free.runReader (Free.runState forwarded 0) 3

-- Факториал с одним изменяемым аккумулятором для n >= 0.
factorial :: Int -> Int
factorial n = fst $ Free.runPure $ Free.runState (loop n) 1
  where
    loop :: Int -> Free (State Int :+: Empty) Int
    loop i
      | i <= 1 = Free.get
      | otherwise = do
          acc <- Free.get
          Free.put (acc * i)
          loop (i - 1)

-- Порядок вложения хендлеров определяет, разделяют ли ветви одну ячейку.
branching :: Expr
branching =
  val #b choice .:
  val #n get .:
  put (#n + if_ #b 1 10) .:
  get

localBranches :: Int -> Expr
localBranches n = allResults $ withState (c n) branching

sharedBranches :: Int -> Expr
sharedBranches n = withState (c n) $ allResults branching

-- Генератор выдаёт квадраты. Результат тела в список не попадает.
squares :: Expr
squares = collect $
  yield (2 * 2) .:
  yield (3 * 3) .:
  42

-- Аналог failing из Free с числовым кодом ошибки.
failure :: Expr
failure = put 1 .: raise 42 .: put 2

-- Клиент использует только операции базы.
users :: Expr
users = withUsersDb $
  val #first (registerUser 10 21) .:
  val #second (registerUser 11 22) .:
  pair (findUser #first) (findUser #second)
