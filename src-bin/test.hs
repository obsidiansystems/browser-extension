{-# Language OverloadedStrings #-}
{-# Language ScopedTypeVariables #-}

import Control.Monad
import Control.Monad.IO.Class
import Reflex.Dom.Core
import Web.Browser.Extension.Message
import Language.Javascript.JSaddle

main :: IO ()
main = mainWidget $ do
  e <- button "Launch extension"
  performEvent_ $ ffor e $ const $ liftIO $ do
    msg <- mkMessage "action" "launch"
    void $ postMessage msg ("*" :: JSString)
  pure ()

