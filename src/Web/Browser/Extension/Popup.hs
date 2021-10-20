{-# Language FlexibleContexts #-}
{-# Language OverloadedStrings #-}
module Web.Browser.Extension.Popup where

import Control.Monad.Fix
import Control.Monad.IO.Class
import qualified JS.Extras.Object as Obj
import Language.Javascript.JSaddle
import Reflex.Dom.Core
import qualified Web.Browser.Extension.Storage as Store

-- | In this particular app, the popup can be launched either by user action
-- (clicking on the icon) or it can be launched by the background page.
popup
  :: ( DomBuilder t m
     , MonadHold t m
     , MonadFix m
     , MonadIO (Performable m)
     , PerformEvent t m
     , PostBuild t m
     )
  => m ()
popup = do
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
