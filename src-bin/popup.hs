{-# Language OverloadedStrings #-}
{-# Language ScopedTypeVariables #-}
module Main where

import Reflex.Dom
import Web.Browser.Extension.Popup

main :: IO ()
main = mainWidget popup
