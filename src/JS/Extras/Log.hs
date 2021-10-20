module JS.Extras.Log where

import Control.Lens
import Control.Monad
import Language.Javascript.JSaddle

consoleLog :: ToJSVal a => a -> JSM ()
consoleLog arg = void $ jsg "console" ^. js1 "log" arg
