{-# Language OverloadedStrings #-}
{-# Language ScopedTypeVariables #-}
module Main where

import Control.Monad.IO.Class
import Reflex.Dom.Core
import qualified JS.Extras.Object as Obj
import qualified Web.Browser.Extension.Storage as Store
import Language.Javascript.JSaddle

main :: IO ()
main = mainWidget $ do
  plus <- button "+"
  pb <- getPostBuild
  n0 <- performEvent $ ffor pb $ \_ -> liftIO $ do
    v <- Store.get ("count" :: JSString)
    mapM valToNumber v
  n <- foldDyn ($) 0 $ leftmost
    [ const <$> fmapMaybe id n0
    , (+1) <$ plus
    ]
  performEvent_ $ ffor (updated n) $ \x -> liftIO $ do
    o <- Obj.singleton ("count" :: JSString) x
    Store.set o Obj.doNothing
  el "div" $ do
    text "Count: " >> display n
