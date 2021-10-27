module Main where

import Reflex.Dom
import JS.Extras.Browser
import Web.Browser.Extension.Background

main :: IO ()
main = mainWidget $ runBrowserT background
