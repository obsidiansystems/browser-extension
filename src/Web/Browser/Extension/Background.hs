{-# Language FlexibleContexts #-}
{-# Language OverloadedStrings #-}
module Web.Browser.Extension.Background where

import Control.Lens ((^.))
import Control.Monad
import Control.Monad.IO.Class
import GHCJS.Foreign
import JS.Extras.Log
import qualified JS.Extras.Object as Obj
import Language.Javascript.JSaddle
import Reflex.Dom.Core
import Web.Browser.Extension.Message

background :: (DomBuilder t m, MonadIO m) => m ()
background = do
  liftIO $ onMessage $ \v -> do
    consoleLog (_incoming_message v)
    action <- mapM valToStr =<< Obj.lookup "action" =<< makeObject (_incoming_message v)
    if action == Just "launch"
      then do
        void $ jsg window ^. js3 open popupPath popupName windowParams
      else pure ()
    pure jsNull
  where
    open, popupPath, popupName, window, windowParams :: JSString
    open = "open"
    popupPath = "popup.jsexe/index.html"
    popupName = ""
    window = "window"
    windowParams = "width=300,height=400,status=no,scrollbars=yes,resizable=no" 
