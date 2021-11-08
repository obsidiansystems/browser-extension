{-|
  Description: A simple example browser extension
-}
{-# Language FlexibleContexts #-}
{-# Language FlexibleInstances #-}
{-# Language GADTs #-}
{-# Language MultiParamTypeClasses #-}
{-# Language OverloadedStrings #-}
{-# Language TemplateHaskell #-}
{-# Language TypeFamilies #-}
module Web.Browser.Extension.Example
  ( popup, page, bg, runMyExtension, icon, Pub(..), Priv(..) )
  where

import Control.Monad.Fix
import Control.Monad.IO.Class
import Control.Monad.Trans
import Control.Monad.Trans.Reader
import Data.Aeson as Aeson
import Data.Aeson.GADT.TH
import Data.Constraint.Extras.TH
import Data.Some
import qualified Data.Text as T
import Language.Javascript.JSaddle
import Reflex.Dom.Core

import JS.Extras.Browser
import JS.Extras.Object as Obj
import Web.Browser.Extension
import Web.Browser.Extension.Log
import Web.Browser.Extension.Message
import Web.Browser.Extension.Simulator
import Web.Browser.Extension.Storage as Store

-- | A public api that doesn't do anything
data Pub a where
  Pub_Test :: Pub ()

deriveArgDict ''Pub
deriveJSONGADT ''Pub

-- | A private api that doesn't do anything
data Priv a where
  Priv_Test :: Priv ()

deriveArgDict ''Priv
deriveJSONGADT ''Priv

instance Extension Pub Priv

handleRequests :: Requests Pub Priv a -> JSM a
handleRequests reqs = case reqs of
  Requests_Public Pub_Test -> pure ()
  Requests_Internal Priv_Test -> pure ()

-- | The browser extension icon
icon :: T.Text
icon = "/images/get_started128.png"

-- | The background page.
bg :: (HasOnMessage Pub Priv m) => m ()
bg = onMessage handleRequests

-- | This a sample page calling the public api. Just for testing
page :: (PostBuild t m, HasLog t m) => PageT t Pub m ()
page = do
  pb <- getPostBuild
  PageT $ tellEvent $ [Some Pub_Test] <$ pb
  responses <- PageT $ lift $ ask
  debug $ ffor responses $ \rsps -> T.pack $ show $ Aeson.encode rsps

-- | In this particular app, the popup can be launched either by user action
-- (clicking on the icon) or it can be launched by the background page.
popup
  :: ( DomBuilder t m
     , MonadHold t m
     , MonadFix m
     , HasStorage m
     , MonadJSM (Performable m)
     , PerformEvent t m
     , HasStorage (Performable m)
     , PostBuild t m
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

-- | This synonym just makes it clear what the expected API is
runMyExtension :: MonadIO m => Browser -> BrowserT Pub Priv m a -> m a
runMyExtension = runBrowserT
