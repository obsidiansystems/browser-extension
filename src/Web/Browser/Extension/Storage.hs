{-# Language CPP #-}
{-# Language FlexibleContexts #-}
{-# Language JavaScriptFFI #-}
{-# Language ScopedTypeVariables #-}

module Web.Browser.Extension.Storage where

import Control.Concurrent.MVar
import Control.Monad
import Control.Monad.IO.Class
import Control.Lens
import Language.Javascript.JSaddle

localStorage :: JSM JSVal
localStorage = jsg "chrome" ^. js "storage" ^. js "local"

set :: Object -> JSCallAsFunction -> IO ()
set o f =
  void $ localStorage ^. js2 "set" o f

get :: ToJSString a => a -> IO JSVal
get k = do
  v <- liftIO newEmptyMVar
  void $ localStorage ^. js2 "get" [toJSString k] (fun $ \_ _ [result] -> liftIO $ putMVar v result)
  takeMVar v
