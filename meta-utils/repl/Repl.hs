-- | В make repl программы мини-языка доступны напрямую, функции библиотеки — с квалификатором Free.
module Repl () where

import Syntax
import Embedding
import Semantics
import Handlers
import Programs
import Free qualified
