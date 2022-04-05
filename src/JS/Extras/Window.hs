{-|
  Description:
    Open a new browser "popup" window.
-}
module JS.Extras.Window where

import Language.Javascript.JSaddle hiding (create)

-- | Browser window configuration. See
-- <https://developer.mozilla.org/en-US/docs/Mozilla/Add-ons/WebExtensions/API/windows/create windows.create>.
data WindowSpec = WindowSpec
  { _windowSpec_height :: Maybe Int
  , _windowSpec_width :: Maybe Int
  , _windowSpec_url :: JSString
  , _windowSpec_name :: JSString
  , _windowSpec_type :: WindowType
  }

-- | Type of window to be opened. See
-- <https://developer.mozilla.org/en-US/docs/Mozilla/Add-ons/WebExtensions/API/windows/CreateType
-- windows.CreateType>.
data WindowType
  = WindowType_Normal
  | WindowType_Popup

-- | Convert a 'WindowType' into a javascript string
windowType :: WindowType -> JSString
windowType = \case
  WindowType_Normal -> "normal"
  WindowType_Popup -> "popup"

-- | A class for things that can create windows
class HasCreateWindow m where
  createWindow :: WindowSpec -> m ()
