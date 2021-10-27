{-|
  Description:
    Bindings to the extension message passing api. See the documentation
    <https://developer.chrome.com/docs/extensions/mv2/messaging/ here>.
-}
{-# Language CPP #-}
{-# Language JavaScriptFFI #-}
{-# Language LambdaCase #-}
{-# Language OverloadedStrings #-}
{-# Language ScopedTypeVariables #-}

module Web.Browser.Extension.Message
  ( onMessage
  , HasOnMessage
  , HasSendMessage(..)
  , Message(..)
  , postMessage
  , mkMessage
  , onWindowMessage
  ) where

import Control.Concurrent.MVar
import Control.Lens
import Control.Monad
import Control.Monad.IO.Class
import Control.Monad.Trans.Reader
import Data.Aeson (Value)
import Data.Text (Text)
import GHCJS.DOM
import GHCJS.DOM.EventM
import GHCJS.DOM.WindowEventHandlers
import JS.Extras.Browser
import JS.Extras.Log
import JS.Extras.Object
import Language.Javascript.JSaddle

class HasSendMessage m where
  -- | Send a message to a listening extension. Can be invoked from a content script or a popup.
  sendMessage :: Object -> m JSVal

instance MonadJSM m => HasSendMessage (BrowserT m) where
  sendMessage msgs = askBrowser >>= \case
    Browser_Chrome b -> extSendMessage b msgs
    Browser_Firefox b -> extSendMessage b msgs

extSendMessage :: MonadJSM m => JSVal -> Object -> m JSVal
extSendMessage b msgs = do
  var <- liftIO newEmptyMVar
  liftJSM
    $ b
    ^. js runtime
    ^. js2
        ("sendMessage"::JSString)
        msgs
        (fun $ \_ _ [rsp] -> liftIO $ putMVar var rsp)
  liftIO $ takeMVar var

runtime :: JSString
runtime = "runtime"

-- | An incoming message that should be received by a listener
newtype Message = Message { unMessage :: JSVal }

class HasOnMessage m where
  -- | Install the onMessage listener. This should be used in the background page
  -- to handle messages sent by the content and popup pages.
  onMessage :: (Message -> JSM (Maybe Value)) -> m ()

instance MonadJSM m => HasOnMessage (BrowserT m) where
  onMessage f = do
    b <- askBrowser
    void $ liftJSM $ unBrowser b
      ^. js runtime
      ^. js ("onMessage"::JSString)
      ^. js1 ("addListener"::JSString) (fun $ \_ _ [request, _sender, sendResponse] -> do
          _ <- call sendResponse sendResponse =<< toJSVal =<< f (Message request)
          pure ())
    pure ()

-- | Post a message from a webpage to the content script
postMessage :: ToJSString a => Object -> a -> JSM JSVal
postMessage msgs targetOrigin = do
  jsg ("window" :: JSString) ^. js2 ("postMessage" :: JSString) msgs targetOrigin

-- | Handle messages content messages
onWindowMessage :: JSM ()
onWindowMessage = do
  win <- currentWindowUnchecked
  void $ win `on` message $ do
    e <- ask
    e' <- liftJSM $ makeObject =<< toJSVal e
    src <- liftJSM $ getProp "source" e'
    srcIsWindow <- liftJSM $ strictEqual src win
    liftJSM $ if srcIsWindow
      then consoleLog ("received window message" :: JSString)
      else consoleLog ("received non-window message" :: JSString)

mkMessage :: Text -> Text -> JSM Object
mkMessage k v = singleton k v
