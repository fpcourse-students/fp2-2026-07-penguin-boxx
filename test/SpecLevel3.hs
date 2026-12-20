module SpecLevel3 where

import Free
import Test.Prelude

tests :: NamedTests
tests = nameTests 3 [TestList [injections, projections, operations, permutations]]

type Row = [] :+: Maybe :+: Either String

injections :: Test
injections = TestList
  [ propertyToTest "тождественное вложение" \(xs :: [Int]) ->
      (inject xs :: [Int]) === xs
  , propertyToTest "первое слагаемое" \xs ->
      (inject xs :: Row Int) === L xs
  , propertyToTest "второе слагаемое" \x ->
      (inject (Just x) :: Row Int) === R (L (Just x))
  , propertyToTest "последнее слагаемое" \x ->
      (inject (x :: Either String Int) :: Row Int) === R (R x)
  ]

projections :: Test
projections = TestList
  [ propertyToTest "извлечение среднего слагаемого" \x ->
      project (R (L x) :: Row Int) === Just x
  , propertyToTest "проекция возвращает вложенный слой" \(xs :: [Int]) ->
      project (inject xs :: Row Int) === Just xs
  , propertyToTest "правая граница" \x ->
      project (R (R x) :: Row Int) === Just x
  , TestCase $ assertEqual "левая граница" (Just [1, 2]) (project (L [1, 2] :: Row Int))
  , TestCase $ assertEqual "неверное слагаемое слева" (Nothing :: Maybe [Int])
      (project (R (L Nothing) :: Row Int))
  , TestCase $ assertEqual "неверное слагаемое в глубине" (Nothing :: Maybe (Either String Int))
      (project (R (L (Just 5)) :: Row Int))
  ]

operations :: Test
operations = TestList
  [ TestCase $ case getC :: Free (Maybe :+: State String) String of
      Impure (R (Get () k)) -> case k "abc" of
        Pure value -> assertEqual "ответ getC" "abc" value
        _ -> assertFailure "после ответа getC ожидался лист"
      _ -> assertFailure "getC должен послать один Get"
  , TestCase $ case putC "abc" :: Free (Maybe :+: State String) () of
      Impure (R (Put value k)) -> case k () of
        Pure () -> assertEqual "аргумент putC" "abc" value
        _ -> assertFailure "после ответа putC ожидался лист"
      _ -> assertFailure "putC должен послать один Put"
  , TestCase $ case choiceC :: Free (Maybe :+: Choice) Bool of
      Impure (R (Choice k)) -> case (k True, k False) of
        (Pure True, Pure False) -> pure ()
        _ -> assertFailure "choiceC должен вернуть ответ без изменений"
      _ -> assertFailure "choiceC должен послать один Choice"
  , TestCase $ assertEqual "getC и putC за Reader" ("abc", "abc") $
      runPure $ runState (runReader cells True) ""
  , TestCase $ assertEqual "choiceC за Reader" [True, False] $
      runPure $ runChoice (runReader choiceC ())
  ]
  where
    cells :: Free (Reader Bool :+: State String :+: Empty) String
    cells = putC "abc" >> getC

permutations :: Test
permutations = TestList
  [ propertyToTest "сначала состояние" \n ->
      localCounter n === [(n + 1, n + 1), (n + 10, n + 10)]
  , propertyToTest "сначала выбор" \n ->
      sharedCounter n === ([n + 1, n + 11], n + 11)
  , TestCase $ assertEqual "дополнительный эффект между сигнатурами" ([6, 16], 16) $
      runPure $ runState (runReader (runChoice program) ()) 5
  ]
  where
    program :: Free (Choice :+: Reader () :+: State Int :+: Empty) Int
    program = counter
