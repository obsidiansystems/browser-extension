{-|
  Description:
    Bindings to the extension message passing api. See the documentation
    <https://developer.chrome.com/docs/extensions/mv2/messaging/ here>.
-}
{-# Language CPP #-}
{-# Language UndecidableInstances #-}

module Web.Browser.Extension.Message
  ( HasOnMessage(..)
  , HasSendMessage(..)
  , postMessage
  , onWindowMessage
  ) where

import Control.Lens ((^.))
import Control.Monad
import Control.Monad.Trans.Reader
import Data.Dependent.Sum (DSum)
import Data.Functor.Identity (Identity)
import Data.Some (Some)
import Data.Text (Text)
import GHCJS.DOM
import GHCJS.DOM.EventM
import GHCJS.DOM.WindowEventHandlers
import JS.Extras.Log
import Language.Javascript.JSaddle
import Reflex
import Web.Browser.Extension.Interface

-- | Class for things that can send a private message to another browser
-- extension component. Typically this is a message from the popup to the
-- background script.
class HasSendMessage t private m | m -> private where
  -- | Send a message to a listening extension. Can be invoked from a content
  -- script or a popup.
  sendMessage :: Event t (private a) -> m (Event t (Either Text a))

-- | Class for things that can receive and process an extension-private
-- message. This is typically the background script.
class HasOnMessage t public private m | m -> public private t where
  -- | Install the onMessage listener. This should be used in the background page
  -- to handle messages sent by the content and popup pages.
  -- onMessage :: (forall a. Requests public private a -> Performable m (r, a)) -> m (Event t [r])
  onMessage :: (Event t (Some (Requests public private)) -> m (Event t (DSum (Requests public private) Identity))) -> m ()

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
