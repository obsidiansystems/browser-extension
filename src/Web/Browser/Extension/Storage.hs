{-|
  Description:
    Bindings to the extension storage api. See the documentation
    <https://developer.chrome.com/docs/extensions/reference/storage/ here>.
-}
{-# Language CPP #-}
{-# Language FlexibleContexts #-}
{-# Language JavaScriptFFI #-}
{-# Language ScopedTypeVariables #-}

module Web.Browser.Extension.Storage
  ( set
  , get
  ) where

import Control.Concurrent.MVar
import Control.Lens ((^.))
import Control.Monad
import Control.Monad.IO.Class
import JS.Extras.Browser
import qualified JS.Extras.Object as Obj
import Language.Javascript.JSaddle

localStorage :: JSVal -> JSM JSVal
localStorage browser = browser ^. js "storage" ^. js "local"

-- | Store an object.
set :: Object -> JSCallAsFunction -> JSM ()
set o f = void $ withBrowser_ $ \b -> localStorage b ^. js2 "set" o f

-- | Look up the value stored at a given key.
get :: ToJSString a => a -> JSM (Maybe JSVal)
get k = do
  v <- liftIO newEmptyMVar
  void
    $ withBrowser_ $ \b -> localStorage b ^.
      js2 "get" [toJSString k] (fun $ \_ _ [result] -> liftIO $ putMVar v result)
  Obj.lookup (toJSString k) =<< makeObject =<< liftIO (takeMVar v)
