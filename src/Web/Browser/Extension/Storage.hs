{-|
  Description:
    Bindings to the extension storage api. See the documentation
    <https://developer.chrome.com/docs/extensions/reference/storage/ here>.
-}
{-# Language CPP #-}
{-# Language FlexibleContexts #-}
{-# Language JavaScriptFFI #-}
{-# Language LambdaCase #-}
{-# Language ScopedTypeVariables #-}

module Web.Browser.Extension.Storage
  ( HasStorage(..)
  ) where

import Control.Concurrent.MVar
import Control.Lens ((^.))
import Control.Monad
import Control.Monad.IO.Class
import JS.Extras.Browser
import qualified JS.Extras.Object as Obj
import Language.Javascript.JSaddle

class HasStorage m where
  set :: Object -> m ()
  get :: JSString -> m (Maybe JSVal)

instance MonadJSM m => HasStorage (BrowserT pub priv m) where
  set o = askBrowser >>= liftJSM . \case
    Browser_Firefox f -> void $ extSetImpl f o
    Browser_Chrome c -> void $ extSetImpl c o
  get k = askBrowser >>= liftJSM . \case
    Browser_Firefox f -> extGetImpl f k
    Browser_Chrome c -> extGetImpl c k

extSetImpl :: JSVal -> Object -> JSM JSVal
extSetImpl browser o = browser
  ^. js ("storage" :: JSString)
  ^. js ("local" :: JSString)
  ^. js2 ("set" :: JSString) o Obj.doNothing

extGetImpl :: JSVal -> JSString -> JSM (Maybe JSVal)
extGetImpl browser k = do
  v <- liftIO newEmptyMVar
  void $ browser
    ^. js2
        ("get" :: JSString)
        [toJSString k]
        (fun $ \_ _ [result] -> liftIO $ putMVar v result)
  Obj.lookup (toJSString k) =<< makeObject =<< liftIO (takeMVar v)
