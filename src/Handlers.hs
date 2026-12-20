-- | Хендлеры и клиентские операции на мини-языке.
module Handlers where

import Embedding
import MetaUtils (todo)
import Syntax

-- Готовые примеры. Ветвь получает продолжение последним параметром.

ask :: Expr
ask = perform #ask []

withReader :: Expr -> Expr -> Expr
withReader value = handle (lam #x #x)
  [ op #ask $ lam #k $ #k @ [value] ]

raise :: Expr -> Expr
raise err = perform #throw [err]

withException :: Expr -> Expr
withException = handle (lam #x $ new #Right [#x])
  [ op #throw $ lam [#err, #k] $ new #Left [#err] ]

get :: Expr
get = perform #get []

put :: Expr -> Expr
put value = perform #put [value]

-- Результат хендлера — функция от состояния. В конце даём ей начальное
-- состояние и получаем Pair с ответом программы и последним состоянием.
withState :: Expr -> Expr -> Expr
withState initial body =
  handle
    (lam #x $ lam #s $ pair #x #s)
    [ op #get $ lam #k $ lam #s $ #k @ [#s] @ [#s]
    , op #put $ lam [#s1, #k] $ lam #s $ #k @ [unit] @ [#s1]
    ]
    body @ [initial]

choice :: Expr
choice = perform #choice []

allResults :: Expr -> Expr
allResults = todo "allResults"

yield :: Expr -> Expr
yield x = perform #yield [x]

collect :: Expr -> Expr
collect = todo "collect"

-- Операции базы. Имена и возраст в примерах кодируем целыми числами.

registerUser :: Expr -> Expr -> Expr
registerUser name age = perform #registerUser [name, age]

findUser :: Expr -> Expr
findUser uid = perform #findUser [uid]

getAll :: Expr
getAll = perform #getAll []

-- Готовый поиск по списку пар Pair(id, user) на мини-языке.
lookupUser :: Expr -> Expr -> Expr
lookupUser uid entries = search @ [uid] @ [entries]
  where
    search = fix @ [lam #rec $ lam #id $ lam #entries $
      match #entries
        [ branch (ctor #Nil []) unit
        , branch (ctor #Cons [#entry, #rest]) $
            if_ (fst_ #entry .== #id)
              (snd_ #entry)
              (#rec @ [#id] @ [#rest])
        ]]

withUsersDb :: Expr -> Expr
withUsersDb = todo "withUsersDb"
