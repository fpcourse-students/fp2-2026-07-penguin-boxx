module SpecLevel2 where

import Embedding
import Free (Free (..), (:+:) (..))
import Free qualified
import Handlers
import Programs
import Semantics
import Syntax
import Test.Prelude hiding (collect)

tests :: NamedTests
tests = nameTests 2
  [ nondeterminismTests
  , yieldTests
  , usersTests
  , exceptionTests
  , choiceTests
  ]

-- Ожидания вычисляем на чистом фрагменте языка.
example :: String -> Expr -> Expr -> Test
example label expected program = TestCase $ assertEqual label (eval expected) (eval program)

list :: [Expr] -> Expr
list = foldr cons nil

nondeterminismTests :: Test
nondeterminismTests = TestList
  [ example "один путь" (list [42]) (allResults 42)
  , example "порядок и повторы" (list [1, 1, 2, 3]) $
      allResults $
        val #a choice .:
        val #b choice .:
        if_ #a 1 (if_ #b 2 3)
  , example "сначала вся левая ветвь" (list [1, 2, 3]) $
      allResults (if_ choice (if_ choice 1 2) 3)
  , example "локальное состояние" (list [pair 1 1, pair 10 10]) (localBranches 0)
  , example "общее состояние" (pair (list [1, 11]) 11) (sharedBranches 0)
  , example "вложенный выбор" (list [list [1, 2]]) $
      allResults (allResults (if_ choice 1 2))
  ]

yieldTests :: Test
yieldTests = TestList
  [ example "пустой генератор" nil (collect 42)
  , example "аргументы вычисляются слева направо" (list [3, 8]) $
      collect (pair (yield 3) (yield 8))
  , example "yield возвращает unit" (list [3, unit]) $ collect (yield (yield 3))
  , example "вложенные генераторы" (list [1, list [2], 3]) $
      collect (yield 1 .: yield (collect (yield 2)) .: yield 3)
  , example "пропуск ask" (list [11, 12]) $
      withReader 10 $ collect (yield (ask + 1) .: yield (ask + 2))
  , propertyToTest "произвольная последовательность" \xs ->
      let values = map c xs in
      eval (collect (foldr ((.:) . yield) 99 values)) === eval (list values)
  ]

usersTests :: Test
usersTests = TestList
  [ example "пустая база" nil (withUsersDb getAll)
  , example "неизвестный номер" unit (withUsersDb (findUser 7))
  , example "два пользователя" (pair (pair 10 21) (pair 11 22)) users
  , example "одинаковые данные, разные номера" (pair 0 1) $
      withUsersDb $ pair (registerUser 3 4) (registerUser 3 4)
  , example "порядок записей" (list [pair 1 (pair 8 9), pair 0 (pair 6 7)]) $
      withUsersDb $ registerUser 6 7 .: findUser 0 .: getAll .: registerUser 8 9 .: getAll
  , example "неизвестный номер в непустой базе" unit $
      withUsersDb (registerUser 1 2 .: findUser 1)
  , example "getAll сохраняет обе записи с одинаковыми данными"
      (list [pair 1 (pair 3 4), pair 0 (pair 3 4)]) $
      withUsersDb (registerUser 3 4 .: registerUser 3 4 .: getAll)
  , example "две независимые базы" (pair 0 0) $
      pair (withUsersDb (registerUser 1 2)) (withUsersDb (registerUser 3 4))
  , propertyToTest "запрос по номеру после нескольких регистраций" \x y ->
      let db = registerUser 1 2 .: registerUser (c x) (c y) .: registerUser 3 4 .: findUser 1 in
      eval (withUsersDb db) === eval (pair (c x) (c y))
  ]

exceptionTests :: Test
exceptionTests = TestList
  [ TestCase $ assertEqual "успех" (Right 10 :: Either String Int) $
      Free.runPure $ Free.runException $ Pure 10
  , propertyToTest "сохраняется первое исключение" \(x :: Int) y ->
      Free.runPure (Free.runException (Free.throw x >> Free.throw y)) === (Left x :: Either Int ())
  , TestCase $ assertEqual "исключение в одной из ветвей" expected $
      Free.runException (Impure (R [Pure 3, Free.throw "stop", Pure 4]))
  , propertyToTest "сначала State" \n -> Free.stateFirst n === Left "error"
  , propertyToTest "сначала Exception" \n -> Free.exceptionFirst n === (Left "error", 1)
  , propertyToTest "успешный ответ после пересылки" \(s :: Int) ->
      Free.runPure (Free.runState (Free.runException successful) s) === (Right s, s + 1)
  ]
  where
    expected :: Free [] (Either String Int)
    expected = Impure [Pure (Right 3), Pure (Left "stop"), Pure (Right 4)]

    successful :: Free (Free.Exception String :+: Free.State Int :+: Free.Empty) Int
    successful = do
      s <- Free.liftF Free.get
      Free.liftF (Free.put (s + 1))
      pure s

choiceTests :: Test
choiceTests = TestList
  [ TestCase $ assertEqual "без choice" [42 :: Int] $ Free.runPure $ Free.runChoice $ Pure 42
  , TestCase $ assertEqual "неравномерное дерево" [1, 2, 2 :: Int] $
      Free.runPure $ Free.runChoice do
        b <- Free.choice
        if b then pure 1 else Free.choice >> pure 2
  , TestCase $ assertEqual "порядок двух выборов"
      [(True, True), (True, False), (False, True), (False, False)] $
      Free.runPure $ Free.runChoice $ (,) <$> Free.choice <*> Free.choice
  , propertyToTest "локальное состояние" \n ->
      Free.localState n === [(n + 1, n + 1), (n + 10, n + 10)]
  , propertyToTest "общее состояние" \n ->
      Free.sharedState n === ([n + 1, n + 11], n + 11)
  , TestCase $ assertEqual "общий префикс и последовательное выполнение ветвей"
      ([3, 7], 7) $ Free.runPure $ Free.runState (Free.runChoice counted) 0
  ]
  where
    counted :: Free (Free.Choice :+: Free.State Int :+: Free.Empty) Int
    counted = do
      n <- Free.liftF Free.get
      Free.liftF (Free.put (n + 1))
      b <- Free.choice
      s <- Free.liftF Free.get
      Free.liftF (Free.put (s + if b then 2 else 4))
      Free.liftF Free.get
