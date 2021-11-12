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
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Constraint.Extras.TH
import Data.Dependent.Sum
import Data.Functor.Identity
import Data.GADT.Compare.TH
import Data.Monoid (First(..))
import Data.Some
import Data.Text (Text)
import qualified Data.Text as T
import Data.Traversable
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
  Priv_Test :: FreshId -> Double -> Priv Double

deriveArgDict ''Priv
deriveJSONGADT ''Priv
deriveGEq ''Priv
deriveGCompare ''Priv

instance Extension Pub Priv

-- | The browser extension icon
icon :: Text
icon = "/images/get_started128.png"

-- | The background page.
bg :: (MonadFix m, Reflex t, Adjustable t m, RequestPopup t m, TriggerEvent t m, MonadIO (Performable m), MonadHold t m, PerformEvent t m, MonadFreshId (Performable m), HasPrivateHandler t Priv m, HasPublicHandler t Pub m) => m ()
bg = do
  (popupE, triggerPopup) <- newTriggerEvent
  (popupRspE, triggerPopupRsp) :: (Event t (FreshId, DSum Pub Identity), (FreshId, DSum Pub Identity) -> IO ()) <- newTriggerEvent
  onPrivateMessage $ \x -> do
    performEvent $ ffor x $ \rs -> for rs $ \(Some reqs) -> do
      rsp <- case reqs of
        Priv_Test key n -> do
          liftIO $ triggerPopupRsp (key, Pub_Test :=> Identity n)
          pure n
      pure $ reqs :=> Identity rsp
  onPublicMessage $ \x -> do
    syncResults <- performEvent $ runSync triggerPopup <$> x
    let (ready, waiting) = readyAndWaiting syncResults
    rec w :: Dynamic t (Map (First FreshId) (p (Some Pub))) <- foldDyn ($) Map.empty $ mergeWith (.)
          [ uncurry Map.insert <$> waiting
          , Map.delete . fst <$> finished
          ]
        let finished = attachWithMaybe' (current w) popupRspE $ \m (key, rsp) ->
              let k = First (Just key)
              in case Map.lookup k m of
                  Nothing -> Nothing
                  Just p -> Just $ (k, rsp <$ p)
    return $ leftmost [ready, snd <$> finished]
  requestPopup $ Just <$> popupE
  where
    attachWithMaybe' a b f = attachWithMaybe f a b
    readyAndWaiting
      :: (Reflex t, Traversable p, Ord key)
      => Event t (p (DSum req (Either key)))
      -> (Event t (p (DSum req Identity)), Event t (First key, p (Some req)))
    readyAndWaiting syncResults =
      let ready = fforMaybe syncResults $ traverse $ \case
            k :=> Right v -> Just $ k :=> Identity v
            _ -> Nothing
          waiting = fforMaybe syncResults $ traverse $ \case
            k :=> Left x -> Just $ (First $ Just x, Some k)
            _ -> Nothing
      in (ready, fmap sequenceA waiting)
    runSync
      :: forall p m. (MonadIO m, MonadFreshId m, Traversable p)
      => (FreshId -> IO ())
      -> p (Some Pub)
      -> m (p (DSum Pub (Either FreshId)))
    runSync triggerPopup rs = for rs $ \(Some reqs) -> do
      rsp <- case reqs of
        Pub_GetBalance -> return $ Right 0
        Pub_Test -> do
          key <- getNextFreshId
          liftIO $ triggerPopup key
          return $ Left key
      pure $ reqs :=> rsp

-- | This a sample page calling the public api. Just for testing
page
  :: (DomBuilder t m
    , PostBuild t m
    , HasLog t m
    , PerformEvent t m
    , MonadIO (Performable m)
    , MonadIO m
    , MonadHold t m
    , MonadFreshId m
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
