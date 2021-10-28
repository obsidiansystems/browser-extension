module JS.Extras.Window where

import Control.Lens ((^.))
import Control.Monad
import GHCJS.Foreign
import JS.Extras.Browser
import JS.Extras.Log
import qualified JS.Extras.Object as Obj
import Language.Javascript.JSaddle hiding (create)
import Reflex.Dom.Core
import Web.Browser.Extension.Message

data WindowSpec = WindowSpec
  { _windowSpec_height :: Int
  , _windowSpec_width :: Int
  , _windowSpec_path :: JSString
  , _windowSpec_name :: JSString
  }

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
      url <- toJSVal $ _windowSpec_path spec
      winType <- toJSVal ("popup" :: JSString)
      Obj.toObject
        [ ("height" :: JSString, h)
        , ("width", w)
        , ("url", url)
        , ("type", winType)
        ]
    void $ unBrowser b ^. js windows ^. js1 create windowObj
