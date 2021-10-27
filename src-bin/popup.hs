{-# Language OverloadedStrings #-}
{-# Language ScopedTypeVariables #-}
module Main where

import Reflex.Dom
import Web.Browser.Extension.Popup
import JS.Extras.Browser

main :: IO ()
main = mainWidget $ runBrowserT popup
