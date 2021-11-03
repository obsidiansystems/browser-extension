{-|
  Description:
    Bindings to the extension message passing api. See the documentation
    <https://developer.chrome.com/docs/extensions/mv2/messaging/ here>.
-}
{-# Language CPP #-}
{-# Language UndecidableInstances #-}

module Web.Browser.Extension.Message
  ( onMessage
  , HasOnMessage
  , HasSendMessage(..)
  , postMessage
  , onWindowMessage
  ) where

import Control.Lens ((^.))
import Control.Monad
import Control.Monad.Trans.Reader
import Data.Text (Text)
import GHCJS.DOM
import GHCJS.DOM.EventM
import GHCJS.DOM.WindowEventHandlers
import JS.Extras.Log
import Language.Javascript.JSaddle
import Reflex
import Web.Browser.Extension.Interface

class HasSendMessage t private m | m -> private where
  -- | Send a message to a listening extension. Can be invoked from a content
  -- script or a popup.
  sendMessage :: Event t (private a) -> m (Event t (Either Text a))

class HasOnMessage public private m | m -> public private where
  -- | Install the onMessage listener. This should be used in the background page
  -- to handle messages sent by the content and popup pages.
  onMessage :: (forall a. Requests public private a -> JSM a) -> m ()

-- | Post a message from a webpage to the content script
postMessage :: ToJSString a => Object -> a -> JSM JSVal
postMessage msgs targetOrigin =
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
