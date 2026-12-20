module SpecLevel1 where

import Control.Monad (foldM)
import Control.Exception (ErrorCall, evaluate, try)
import Data.Map.Strict qualified as Map
import Embedding
import Free (Free (..), (:+:) (..))
import Free qualified
import Handlers
import Programs
import Semantics
import Syntax
import Test.Prelude

tests :: NamedTests
tests = nameTests 1 [traceTests, machineTests, freeTests, stateTests]

traceTests :: Test
traceTests = TestList
  [ propertyToTest "стек восстанавливает исходное выражение" \outer inner n ->
      let (stack, _, _, _) = traceAsk outer inner n in
      foldM plug ask stack === Just (traceProgram outer inner n)
  , propertyToTest "продолжение заканчивается на границе Reader" \outer inner n ->
      let (_, captured, _, _) = traceAsk outer inner n in
      case reverse captured of
        HandlerFrame env handler : _ -> (env, handler) === (Map.empty, doubleReader n)
        _ -> counterexample "проверьте последний фрейм продолжения" False
  , propertyToTest "части стека стыкуются в исходном порядке" \outer inner n ->
      let (stack, captured, rest, _) = traceAsk outer inner n in
      captured ++ rest === stack
  , propertyToTest "результат" \outer inner n ->
      let (_, _, _, result) = traceAsk outer inner n in
      result - outer === 2 * (inner + n)
  ]
  where
    plug hole = \case
      BinOpR op (Number value) -> Just (BinOp op (c value) hole)
      HandlerFrame env handler | Map.null env -> Just (HandleIn handler hole)
      _ -> Nothing

machineTests :: Test
machineTests = TestList
  [ check "обычный возврат" 42 $ handle (lam #x $ #x + 1) [] 41
  , check "return видит окружение определения хендлера" 42 $
      val #n 40 $ handle (lam #x $ #n + #x) [] (val #n 0 2)
  , check "читатель внутри читателя" 11 $ withReader 9 $ withReader 11 ask
  , check "поиск идёт от места вызова" 22 $
      withReader 1 $ val #f (lam [] ask) $ withReader 22 (#f @ [])
  , check "ветвь видит окружение определения, продолжение — окружение операции" 42 $
      val #n 20 $ withReader #n $ val #n 22 $ ask + #n
  , check "ветвь return может обратиться к внешнему хендлеру" 13 $
      withReader 3 $ handle (lam #x $ #x + ask) [] 10
  , check "операция в ветви идёт наружу" 18 $
      withReader 8 $ handle (lam #x #x)
        [op #ask $ lam #k $ #k @ [ask + 1]] (ask + ask)
  , check "обычный возврат и возврат из продолжения" 126 $ traceProgram 100 10 3
  , check "промежуточный хендлер восстанавливается" 41 $
      withReader 4 $ handle (lam #x $ #x + 1)
        [op #ten $ lam #k $ #k @ [10]] (ask * perform #ten [])
  , check "результат ветви не проходит через return" 7 $
      handle (lam #x $ #x + 100) [op #stop $ lam #k 7] (perform #stop [] + 10)
  , check "аргументы операции и их порядок" 19 $
      withReader 1 $ handle (lam #x #x)
        [op #sub $ lam [#a, #b, #k] $ #k @ [#a - #b]]
        (perform #sub [20, ask])
  , check "одно продолжение можно вызвать дважды" 32 $
      handle (lam #x $ #x + 1)
        [op #ask $ lam #k $ #k @ [1] + #k @ [2]] (10 * ask)
  , check "продолжение можно сохранить и вызвать после выхода из ветви" 16 $
      val #saved (handle (lam #x $ 2 * #x) [op #ask $ lam #k #k] (ask + 1)) $
        #saved @ [2] + #saved @ [4]
  , TestCase $ assertEqual "аргументы конструктора слева направо" (Object "Left" [Number 1]) $
      eval $ withException $ pair (raise 1) (raise 2)
  , TestCase $ assertEqual "состояние после пересылки" (Object "Pair" [Number 10, Number 7]) $
      eval inLanguage
  , TestCase $ try @ErrorCall (evaluate (eval (handle (lam #x #x) [] ask))) >>= \case
      Left _ -> pure ()
      Right _ -> assertFailure "запрос без хендлера должен завершиться ошибкой"
  ]
  where
    check label expected = TestCase . assertEqual label (Number expected) . eval

freeTests :: Test
freeTests = TestList
  [ propertyToTest "форма дерева двух send" \x y ->
      let tree = Free.predictTree x y in
      leaves tree === Just [[x, x + 1], [y, y + 1]]
  , TestCase $ assertEqual "pure" (Pure 2 :: Free [] Int) (pure 2)
  , propertyToTest "send на одном слое" \(xs :: [Int]) ->
      Free.send xs === Impure (map Pure xs)
  , TestCase $ assertEqual "fmap сохраняет уровни"
      (Impure [Pure 2, Impure [Pure 3], Impure []])
      (fmap (+ 1) (Impure [Pure 1, Impure [Pure 2], Impure []] :: Free [] Int))
  , TestCase $ assertEqual "функция в листе применяется ко всему дереву"
      (Impure [Pure 4, Impure []])
      (Pure (+ 1) <*> Impure [Pure 3, Impure []] :: Free [] Int)
  , TestCase $ assertEqual "сначала дерево функций"
      (Impure [Impure [Pure 4, Pure 5], Impure [Pure 6, Pure 8]])
      (Impure [Pure (+ 1), Pure (* 2)] <*> Impure [Pure 3, Pure 4] :: Free [] Int)
  , TestCase $ assertEqual "продолжение в каждом листе"
      (Impure [Impure [Pure 1, Pure 2], Impure [Impure [Pure 3, Pure 4]]])
      (Impure [Pure 1, Impure [Pure 3]] >>= \x -> Impure [Pure x, Pure (x + 1)] :: Free [] Int)
  , TestCase $ assertEqual "пустой узел" (Impure [] :: Free [] Int)
      (Impure [] >> Pure 0)
  ]

-- Проверяем число слоёв и значения, не запуская методы из той же задачи.
leaves :: Free [] a -> Maybe [[a]]
leaves = \case
  Impure rows -> traverse row rows
  _ -> Nothing
  where
    row = \case
      Impure cells -> traverse leaf cells
      _ -> Nothing
    leaf = \case
      Pure x -> Just x
      _ -> Nothing

stateTests :: Test
stateTests = TestList
  [ propertyToTest "начальное состояние" \(s :: Int) ->
      Free.runPure (Free.runState Free.get s) === (s, s)
  , propertyToTest "смена состояния" \(s :: Int) t ->
      Free.runPure (Free.runState (Free.put t >> Free.get) s) === (t, t)
  , propertyToTest "одно Ask в остаточном дереве" \s d ->
      case Free.runState forwarded s of
        Impure (L (Free.Ask () k)) -> case k d of
          Pure result -> result === (7 + d, 7)
          _ -> counterexample "после ответа ожидался лист" False
        _ -> counterexample "ожидался запрос Ask" False
  , TestCase $ assertEqual "у каждой ветви своя копия состояния"
      (Impure [Pure ((), 3), Pure ((), 8)])
      (Free.runState (Free.put 3 >> Impure (R [Pure (), Free.put 8])) (0 :: Int))
  , TestCase $ assertEqual "между запросами"
      (20, 12) $ Free.runPure $ Free.runReader (Free.runState twoRequests 4) 8
  ]
  where
    twoRequests :: Free (Free.State Int :+: Free.Reader Int :+: Free.Empty) Int
    twoRequests = do
      a <- Free.get
      b <- Free.liftF Free.ask
      Free.put (a + b)
      c1 <- Free.liftF Free.ask
      d <- Free.get
      pure (c1 + d)
