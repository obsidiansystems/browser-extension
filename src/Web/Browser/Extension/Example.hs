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
import Data.Aeson as Aeson
import Data.Aeson.GADT.TH
import Data.Constraint.Extras.TH
import Data.Dependent.Sum
import Data.Functor.Identity
import Data.GADT.Compare.TH
import Data.Some
import qualified Data.Text as T
import Data.Traversable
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
deriveGEq ''Pub
deriveGCompare ''Pub

-- | A private api that doesn't do anything
data Priv a where
  Priv_Test :: Double -> Priv Double

deriveArgDict ''Priv
deriveJSONGADT ''Priv
deriveGEq ''Priv
deriveGCompare ''Priv

instance Extension Pub Priv

handlePubRequests :: (Monad m, Traversable f) => f (Some Pub) -> m (f (DSum Pub Identity))
handlePubRequests rs = for rs $ \(Some reqs) -> do
  rsp <- case reqs of
    Pub_Test -> pure ()
  pure $ reqs :=> Identity rsp

handlePrivRequests :: (Monad m, Traversable f) => f (Some Priv) -> m (f (DSum Priv Identity))
handlePrivRequests rs = for rs $ \(Some reqs) -> do
  rsp <- case reqs of
    (Priv_Test n) -> pure n
  pure $ reqs :=> Identity rsp

-- | The browser extension icon
icon :: T.Text
icon = "/images/get_started128.png"

-- | The background page.
bg :: (PerformEvent t m, HasPrivateHandler t Priv m, HasPublicHandler t Pub m) => m ()
bg = do
  onPrivateMessage $ \x -> performEvent $ handlePrivRequests <$> x
  onPublicMessage $ \x -> performEvent $ handlePubRequests <$> x

-- | This a sample page calling the public api. Just for testing
page :: (PostBuild t m, HasLog t m, PerformEvent t m, MonadIO (Performable m), MonadIO m) => PageT t Pub m ()
page = do
  pb <- getPostBuild
  responses <- sendPublicMessage $ Pub_Test <$ pb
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
     , HasSendMessage t Priv m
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
  rsp <- sendMessage $ Priv_Test <$> updated n
  el "div" $ do
    text "Count: " >> display n
  el "div" $ do
    text "Response: "
    display =<< holdDyn "" (T.pack . show <$> rsp)

-- | This synonym just makes it clear what the expected API is
runMyExtension :: MonadIO m => Browser -> BrowserT t Pub Priv m a -> m a
runMyExtension = runBrowserT
