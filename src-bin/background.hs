module Main where

import Control.Monad.IO.Class
import Reflex.Dom.Core
import Web.Browser.Extension.Message

main :: IO ()
main = mainWidget $ liftIO listen
