module Web.Browser.Extension.Background where

import Control.Lens ((^.))
import Control.Monad
import GHCJS.Foreign
import JS.Extras.Browser
import JS.Extras.Log
import qualified JS.Extras.Object as Obj
import JS.Extras.Window
import Language.Javascript.JSaddle hiding (create)
import Reflex.Dom.Core
import Web.Browser.Extension.Message

background
  :: ( MonadJSM m
     , HasOnMessage pub priv m
     -- , HasCreateWindow m
     )
  => m ()
background = return ()
--   onMessage $ \v -> do
--     consoleLog v
--     pure jsNull
--   -- action <- liftJSM $ mapM valToStr =<< Obj.lookup "action" =<< makeObject (unMessage msg)
  -- let popupSpec = WindowSpec
  --       { _windowSpec_height = 400
  --       , _windowSpec_width = 300
  --       , _windowSpec_path = "/popup.jsexe/index.html"
  --       , _windowSpec_name = "Popup"
  --       }
  -- if action == Just "launch"
  --   then createWindow popupSpec
  --   else pure ()

