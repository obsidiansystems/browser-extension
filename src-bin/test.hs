{-# Language OverloadedStrings #-}
{-# Language ScopedTypeVariables #-}

import Control.Monad
import Reflex.Dom
import Web.Browser.Extension.Message
import Language.Javascript.JSaddle

main :: IO ()
main = mainWidget $ do
  e <- button "Launch extension"
  performEvent_ $ ffor e $ const $ liftJSM $ do
    msg <- mkMessage "action" "launch"
    void $ postMessage msg ("*" :: JSString)
  pure ()

