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
-- that it is generally __unsafe__ to sample 'Behavior's when this event
-- fired; The precise mechanics of when the event is fired depend on the
-- browser, and the instance of 'OnInstalled'.
class Monad m => OnInstalled t m where
  -- | Get an "onInstalled" handler for this action.
  getOnInstalled :: m (Event t InstallEvent)
