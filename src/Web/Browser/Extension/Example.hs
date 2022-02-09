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
import Control.Monad.FreshId
import Control.Monad.IO.Class
import Data.Aeson as Aeson
import Data.Aeson.GADT.TH
import Data.Constraint.Extras.TH
import Data.Dependent.Sum
import Data.Functor.Identity
import Data.GADT.Compare.TH
import Data.Some
import Data.Text (Text)
import qualified Data.Text as T
import Language.Javascript.JSaddle
import Reflex.Dom.Core

import JS.Extras.Browser
import JS.Extras.Object as Obj
import Web.Browser.Extension
import Web.Browser.Extension.Log
import Web.Browser.Extension.Message
import Web.Browser.Extension.Popup
import Web.Browser.Extension.Simulator
import Web.Browser.Extension.Storage as Store

-- | A public api that doesn't do anything
data Pub a where
  Pub_GetBalance :: Pub Int
  Pub_Test :: Pub Double

deriveArgDict ''Pub
deriveJSONGADT ''Pub
deriveGEq ''Pub
deriveGCompare ''Pub

-- | A private api that doesn't do anything
data Priv a where
  Priv_Unit :: Priv ()
  Priv_Test :: PopupId -> Double -> Priv Double

deriveArgDict ''Priv
deriveJSONGADT ''Priv
deriveGEq ''Priv
deriveGCompare ''Priv

instance Extension Pub Priv

-- | The browser extension icon
icon :: Text
icon = "/images/get_started128.png"

-- | The background page.
bg :: forall t m. 
  ( MonadFix m
  , RequestPopup t m
  , TriggerEvent t m
  , MonadIO (Performable m)
  , MonadHold t m
  , PerformEvent t m
  , MonadFreshId (Performable m)
  , HasPrivateHandler t Priv m
  , HasPublicHandler t Pub m
  ) => m ()
bg = do
  let handlePrivate :: ((PopupId, DSum Pub Identity) -> IO ()) -> Message Priv -> Performable m (DSum Priv Identity)
      handlePrivate reply (Message _ (Some reqs)) = do
         rsp <- case reqs of
           Priv_Unit -> return ()
           Priv_Test key n -> do
             liftIO $ reply (key, Pub_Test :=> Identity n)
             pure n
         pure $ reqs :=> Identity rsp
      handlePublic :: (PopupId -> IO ()) -> Message Pub -> Performable m (DSum Pub (Either PopupId))
      handlePublic trigger (Message _ (Some reqs)) = do
        rsp <- case reqs of
          Pub_GetBalance -> return $ Right 0
          Pub_Test -> do
            key <- getNewPopupId
            liftIO $ trigger key
            return $ Left key
        pure $ reqs :=> rsp
  crossoverMessageHandler handlePublic handlePrivate

-- | This a sample page calling the public api. Just for testing
page
  :: (DomBuilder t m
    , PostBuild t m
    , HasLog t m
    , PerformEvent t m
    , MonadIO (Performable m)
    , MonadIO m
    , MonadHold t m
    , MonadFix m
    )
  => PageT t Pub m ()
page = do
  click <- button "launch popup"
  responses <- sendPublicMessage $ Pub_Test <$ click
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
     , HasPopupId m
     )
  => m ()
popup = do
  myId <- askPopupId
  case myId of
    Nothing -> do
      el "h1" $ text "Default popup"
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
    Just key -> do
      el "h1" $ text "Requested popup"
      n <- count =<< button "+"
      rsp <- sendMessage $ Priv_Test key <$> updated n
      el "div" $ do
        text "Response: "
        display =<< holdDyn "" (T.pack . show <$> rsp)

-- | This synonym just makes it clear what the expected API is
runMyExtension :: MonadIO m => Browser -> BrowserT t Pub Priv m a -> m a
runMyExtension = runBrowserT
