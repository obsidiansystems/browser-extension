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
  , HasPublicMessage(..)
  ) where

import Data.Dependent.Sum (DSum)
import Data.Functor.Identity (Identity)
import Data.Some (Some)
import Data.Text (Text)
import Reflex

-- | Class for things that can send a private message to another browser
-- extension component. Typically this is a message from the popup to the
-- background script.
class HasSendMessage t private m | m -> private where
  -- | Send a message to a listening extension. Can be invoked from a popup.
  sendMessage :: Event t (private a) -> m (Event t (Either Text a))

-- | This is mainly used for testing the public api (see 'Web.Browser.Extension.Simulator.PageT', which
-- simulates the content script).
class HasPublicMessage t pub m | m -> pub where
  sendPublicMessage :: Event t (pub a) -> m (Event t (Either Text a))

-- | The background script runs this handler to respond to public api requests
-- (i.e., those originating from the content script)
class HasPublicHandler t public m | m -> public t where
  onPublicMessage
    :: (forall p. Traversable p => Event t (p (Some public)) -> m (Event t (p (DSum public Identity))))
    -> m ()

-- | The background script runs this handler to respond to private api requests
-- (i.e., those originating from popups)
class HasPrivateHandler t private m | m -> private t where
  onPrivateMessage
    :: (forall p. Traversable p => Event t (p (Some private)) -> m (Event t (p (DSum private Identity))))
    -> m ()
