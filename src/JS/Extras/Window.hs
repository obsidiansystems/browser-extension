{-|
  Description:
    Open a new browser "popup" window.
-}
module JS.Extras.Window where

import Control.Lens ((^.))
import Control.Monad
import JS.Extras.Browser
import qualified JS.Extras.Object as Obj
import Language.Javascript.JSaddle hiding (create)

-- | Browser window configuration. See
-- <https://developer.mozilla.org/en-US/docs/Mozilla/Add-ons/WebExtensions/API/windows/create windows.create>.
data WindowSpec = WindowSpec
  { _windowSpec_height :: Int
  , _windowSpec_width :: Int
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

instance MonadJSM m => HasCreateWindow (BrowserT pub priv m) where
  createWindow spec = askBrowser >>= \b -> liftJSM $ do
    let windows, create :: JSString
        windows = "windows"
        create = "create"
    windowObj <- do
      h <- toJSVal $ _windowSpec_height spec
      w <- toJSVal $ _windowSpec_width spec
      url <- toJSVal $ _windowSpec_url spec
      winType <- toJSVal $ windowType $ _windowSpec_type spec
      Obj.toObject
        [ ("height" :: JSString, h)
        , ("width", w)
        , ("url", url)
        , ("type", winType)
        ]
    void $ unBrowser b ^. js windows ^. js1 create windowObj
