{-# Language FlexibleContexts #-}
{-# Language OverloadedStrings #-}
module Web.Browser.Extension.Popup where

import Control.Monad.Fix
import qualified JS.Extras.Object as Obj
import Language.Javascript.JSaddle
import Reflex.Dom.Core
import qualified Web.Browser.Extension.Storage as Store
import qualified Web.Browser.Extension.Message as Message
import JS.Extras.Browser
import Data.Functor.Identity

import Web.Browser.Extension.Simulator

-- | In this particular app, the popup can be launched either by user action
-- (clicking on the icon) or it can be launched by the background page.
popup
  :: ( DomBuilder t m
     , MonadHold t m
     , MonadFix m
     , MonadJSM (Performable m)
     , PerformEvent t m
     , PostBuild t m
     , Store.HasStorage (Performable m)
     )
  => m ()
popup = do
  plus <- button "+"
  pb <- getPostBuild
  n0 <- performEvent $ ffor pb $ \_ -> do
    v <- Store.get ("count" :: JSString)
    liftJSM $ mapM valToNumber v
  n <- foldDyn ($) 0 $ leftmost
    [ const <$> fmapMaybe id n0
    , (+1) <$ plus
    ]
  performEvent_ $ ffor (updated n) $ \x -> do
    o <- liftJSM $ Obj.singleton ("count" :: JSString) x
    Store.set o
  el "div" $ do
    text "Count: " >> display n
