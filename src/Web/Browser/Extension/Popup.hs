{-|
  Description:
    Request a popup with a way to get some initial state
-}
module Web.Browser.Extension.Popup where

import Control.Monad.FreshId
import Reflex

-- | Ask for a popup to be opened
class (Reflex t) => RequestPopup t m | m -> t where
  requestPopup :: Event t (Maybe FreshId) -> m ()

-- | Allows a popup to check its own id
class HasPopupId m where
  askPopupId :: m (Maybe FreshId)
