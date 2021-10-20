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
import JS.Extras.Log
import JS.Extras.Object
import Language.Javascript.JSaddle

chromeRuntime :: JSM JSVal
chromeRuntime = jsg ("chrome" :: JSString) ^. js ("runtime" :: JSString)

-- | An incoming message that should be received by a listener
data Incoming = Incoming
  { _incoming_message :: JSVal
  , _incoming_sender :: JSVal
  }

-- | Install the onMessage listener. This should be used in the background page
-- to handle messages sent by the content and popup pages.
onMessage
  :: ToJSVal reply
  => (Incoming -> IO reply) -- ^ Produce a reply for the sender
  -> IO ()
onMessage f =
  void
    $ chromeRuntime
    ^. js ("onMessage"::JSString)
    ^. js1 ("addListener"::JSString) (fun $ \_ _ [request, sender, sendResponse] -> void $
        call sendResponse sendResponse =<< toJSVal =<< f (Incoming request sender))

-- | Send a message to a listening extension. Can be invoked from a content script or a popup.
sendMessage :: Object -> IO JSVal
sendMessage msgs = do
  var <- newEmptyMVar
  void $ chromeRuntime ^. js2 ("sendMessage"::JSString) msgs (fun $ \_ _ [response] -> liftIO $ putMVar var response)
  takeMVar var

-- | Post a message from a webpage to the content script
postMessage :: ToJSString a => Object -> a -> IO JSVal
postMessage msgs targetOrigin = do
  jsg ("window" :: JSString) ^. js2 ("postMessage" :: JSString) msgs targetOrigin

-- | Handle messages content messages
onWindowMessage :: IO ()
onWindowMessage = do
  win <- currentWindowUnchecked
  void $ win `on` message $ do
    e <- ask
    e' <- liftIO $ makeObject =<< toJSVal e
    src <- liftIO $ getProp "source" e'
    srcIsWindow <- liftIO $ strictEqual src win
    liftIO $ if srcIsWindow
      then consoleLog ("received window message" :: JSString)
      else consoleLog ("received non-window message" :: JSString)

mkMessage :: Text -> Text -> IO Object
mkMessage k v = singleton k v
