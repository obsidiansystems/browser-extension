{-| Description: Logging in javascript -}
module JS.Extras.Log where

import Prelude hiding (log)

import Control.Lens
import Control.Monad
import Language.Javascript.JSaddle

-- | console.log
consoleLog :: (MonadJSM m, ToJSVal a) => a -> m ()
consoleLog arg = void $ liftJSM $ jsg console ^. js1 log arg
  where
    console, log :: JSString
    console = "console"
    log = "log"
