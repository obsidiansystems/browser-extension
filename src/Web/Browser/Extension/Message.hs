{-|
  Description:
    Bindings to the extension message passing api. See the documentation
    <https://developer.chrome.com/docs/extensions/mv2/messaging/ here>.
-}
{-# Language CPP #-}
{-# Language UndecidableInstances #-}

module Web.Browser.Extension.Message
  ( HasPublicHandler(..)
  , HasPrivateHandler(..)
  , HasSendMessage(..)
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
  -- | Send a message to a listening extension. Can be invoked from a popup.
  sendMessage :: Event t (private a) -> m (Event t (Either Text a))

-- | The background script runs this handler to respond to public api requests
-- (i.e., those originating from the content script)
class HasPublicHandler t public m | m -> public t where
  onPublicMessage
    :: (Event t (Some public)
        -> m (Event t (DSum public Identity)))
    -> m ()

-- | The background script runs this handler to respond to private api requests
-- (i.e., those originating from popups)
class HasPrivateHandler t private m | m -> private t where
  onPrivateMessage
    :: (Event t (Some private)
        -> m (Event t (DSum private Identity)))
    -> m ()
