{-# Language OverloadedStrings #-}
{-# Language ScopedTypeVariables #-}
module Main where

import Reflex.Dom.Core
import Web.Browser.Extension.Popup

main :: IO ()
main = mainWidget popup
