{-# LANGUAGE UndecidableInstances #-}
{-|
  Description:
    Request a popup with a way to get some initial state
-}
module Web.Browser.Extension.Popup where

import Control.Monad.Trans.Reader
import Control.Monad.Trans.Maybe
import Control.Monad.FreshId
import Control.Monad.Trans
import GHC.Generics
import Reflex

import qualified Language.Javascript.JSaddle as JS
import qualified Data.Aeson as Aeson

-- | Ask for a popup to be opened. If the identifier is 'Nothing', then the
-- popup has no initial state. Popups opened by user action (i.e., clicking on
-- the icon) have no identifier.  The identifier of the popup is used to
-- facilitate communication between the background script and the popup.
class (Reflex t) => RequestPopup t m | m -> t where
  requestPopup :: Event t (Maybe PopupId) -> m ()
  -- | Nothing for width or height would let the browser choose the ideal size.
  requestSizedPopup :: (Maybe Int, Maybe Int) -> Event t (Maybe PopupId) -> m ()

-- | Allows a popup to check its own id
class HasPopupId m where
  askPopupId :: m (Maybe PopupId)

-- | Identifier for a user-requested popup
newtype PopupId = PopupId { unPopupId :: FreshId }
  deriving (Generic, Read, Show, Ord, Eq, Aeson.ToJSONKey, Aeson.FromJSONKey)

instance Aeson.ToJSON PopupId
instance Aeson.FromJSON PopupId

instance JS.FromJSVal PopupId where
  fromJSVal v = runMaybeT $ do
    val <- MaybeT $ JS.fromJSVal v
    case Aeson.fromJSON val of
      Aeson.Success a -> return a
      Aeson.Error err -> fail err

instance JS.ToJSVal PopupId where
  toJSVal = JS.toJSVal . Aeson.toJSON

-- | Request a new popup identifier
getNewPopupId :: MonadFreshId m => m PopupId
getNewPopupId = PopupId <$> getNextFreshId

instance (HasPopupId m, Monad m) => HasPopupId (EventWriterT t w m) where
  askPopupId = lift askPopupId

instance (RequestPopup t m, Monad m) => RequestPopup t (ReaderT e m) where
  requestPopup = lift . requestPopup
  requestSizedPopup size = lift . requestSizedPopup size