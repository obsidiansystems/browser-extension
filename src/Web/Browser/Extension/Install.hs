{-|
  Description:
    Allows an extension to tell when it was "installed" — meaning the
    initial install by the user, an update to the extension, or an
    update /to the browser/. This corresponds to binding the
    "onInstalled" event. See the documentation
    <https://developer.chrome.com/docs/extensions/reference/runtime/#event-onInstalled here>.
-}
module Web.Browser.Extension.Install where

import Data.Text (Text)

import qualified Control.Monad.Writer.Strict as StrWriter
import qualified Control.Monad.State.Strict as StrState
import qualified Control.Monad.RWS.Strict as StrRWS
import qualified Control.Monad.RWS as RWS
import qualified Control.Monad.Writer as Writer
import qualified Control.Monad.State as State
import Control.Monad.Trans.Maybe
import Control.Monad.Reader
import Control.Monad.Except

import Reflex.BehaviorWriter.Base
import Reflex.DynamicWriter.Base
import Reflex.TriggerEvent.Base
import Reflex.EventWriter.Base
import Reflex.PostBuild.Base
import Reflex.Requester.Base
import Reflex.Query.Base
import Reflex.Class

-- | Why is the extension being notified? This data type allows one to
-- disambiguate between the possible causes for an "onInstall" event to
-- be triggered. In a way this corresponds to
-- <https://developer.chrome.com/docs/extensions/reference/runtime/#type-OnInstalledReason
-- this type> from the WebExtension API, but it also carries the data of
-- the event's "details" object.
data InstallEvent
  = InstallEvent_Install -- ^ The extension was installed.
  | InstallEvent_Update Text
  -- ^ The extension was updated. The 'Text' value corresponds to the
  -- /previous/ version of the extension.
  | InstallEvent_BrowserUpdate
  -- ^ The browser hosting us was updated.

-- | Monads which are aware of the "onInstall" event happening. Note
-- that this event firing has no correlation with other events, or other
-- monadic actions, and the precise conditions for it to fire are
-- entirely determined by the implementation of 'OnInstalled'. Thus,
-- care must be taken that any resources accessed when the event is
-- fired are in a consistent state.
--
-- The implementation of this class for 'BrowserT' is intended to be
-- used in the extension's background script. It fires as promptly as
-- possible after the browser invokes the "onInstalled" event.
-- Conditions for this event being fired are browser-specific.
class Monad m => OnInstalled t m where
  -- | Get an "onInstalled" handler for this action.
  getOnInstalled :: m (Event t InstallEvent)

instance OnInstalled t m => OnInstalled t (ReaderT r m) where
  getOnInstalled = lift getOnInstalled

instance OnInstalled t m => OnInstalled t (State.StateT s m) where
  getOnInstalled = lift getOnInstalled

instance OnInstalled t m => OnInstalled t (StrState.StateT s m) where
  getOnInstalled = lift getOnInstalled

instance (Monoid w, OnInstalled t m) => OnInstalled t (Writer.WriterT w m) where
  getOnInstalled = lift getOnInstalled

instance (Monoid w, OnInstalled t m) => OnInstalled t (StrWriter.WriterT w m) where
  getOnInstalled = lift getOnInstalled

instance (Monoid w, OnInstalled t m) => OnInstalled t (RWS.RWST r w s m) where
  getOnInstalled = lift getOnInstalled

instance (Monoid w, OnInstalled t m) => OnInstalled t (StrRWS.RWST r w s m) where
  getOnInstalled = lift getOnInstalled

instance OnInstalled t m => OnInstalled t (ExceptT e m) where
  getOnInstalled = lift getOnInstalled

instance OnInstalled t m => OnInstalled t (MaybeT m) where
  getOnInstalled = lift getOnInstalled

-- Lifting instance for Reflex transformers.. I think these are all:

instance OnInstalled t m => OnInstalled t (PostBuildT t m) where
  getOnInstalled = lift getOnInstalled

instance OnInstalled t m => OnInstalled t (TriggerEventT t m) where
  getOnInstalled = lift getOnInstalled

instance OnInstalled t m => OnInstalled t (RequesterT t req resp m) where
  getOnInstalled = lift getOnInstalled

instance OnInstalled t m => OnInstalled t (QueryT t q m) where
  getOnInstalled = lift getOnInstalled

instance OnInstalled t m => OnInstalled t (DynamicWriterT t w m) where
  getOnInstalled = lift getOnInstalled

instance OnInstalled t m => OnInstalled t (EventWriterT t w m) where
  getOnInstalled = lift getOnInstalled

instance OnInstalled t m => OnInstalled t (BehaviorWriterT t w m) where
  getOnInstalled = lift getOnInstalled
