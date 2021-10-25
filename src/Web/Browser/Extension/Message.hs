{-|
  Description:
    Bindings to the extension message passing api. See the documentation
    <https://developer.chrome.com/docs/extensions/mv2/messaging/ here>.
-}
{-# Language CPP #-}
{-# Language JavaScriptFFI #-}
{-# Language OverloadedStrings #-}
{-# Language ScopedTypeVariables #-}

module Web.Browser.Extension.Message
  ( onMessage
  , onWindowMessage
  , sendMessage
  , Incoming(..)
  , postMessage
  , mkMessage
  ) where

import Control.Concurrent.MVar
import Control.Lens
import Control.Monad
import Control.Monad.IO.Class
import Control.Monad.Trans.Reader
import Data.Text (Text)
import GHCJS.DOM
import GHCJS.DOM.EventM
import GHCJS.DOM.WindowEventHandlers
import JS.Extras.Browser
import JS.Extras.Log
import JS.Extras.Object
import Language.Javascript.JSaddle

runtime :: JSString
runtime = "runtime"

-- | An incoming message that should be received by a listener
data Incoming = Incoming
  { _incoming_message :: JSVal
  , _incoming_sender :: JSVal
  }

-- | Install the onMessage listener. This should be used in the background page
-- to handle messages sent by the content and popup pages.
onMessage
  :: ToJSVal reply
  => (Incoming -> JSM reply) -- ^ Produce a reply for the sender
  -> JSM ()
onMessage f = withBrowser_ $ \b -> b
  ^. js runtime
  ^. js ("onMessage"::JSString)
  ^. js1 ("addListener"::JSString) (fun $ \_ _ [request, sender, sendResponse] -> void $
      call sendResponse sendResponse =<< toJSVal =<< f (Incoming request sender))

-- | Send a message to a listening extension. Can be invoked from a content script or a popup.
sendMessage :: Object -> JSM JSVal
sendMessage msgs = do
  var <- liftIO newEmptyMVar
  withBrowser_ $ \b -> b
    ^. js runtime
    ^.  js2 ("sendMessage"::JSString) msgs (fun $ \_ _ [response] -> liftIO $ putMVar var response)
  liftIO $ takeMVar var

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
