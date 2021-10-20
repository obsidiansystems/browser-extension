module Main where

import Control.Monad.IO.Class
import GHCJS.Foreign
import JS.Extras.Log
import Reflex.Dom.Core
import Web.Browser.Extension.Message

main :: IO ()
main = mainWidget $ liftIO $ onMessage $ \v ->
  consoleLog (_incoming_message v) >> pure jsNull
