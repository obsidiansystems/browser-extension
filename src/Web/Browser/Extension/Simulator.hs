{-# Language CPP #-}
{-# Language DataKinds #-}
{-# Language FlexibleInstances #-}
{-# Language GADTs #-}
{-# Language GeneralizedNewtypeDeriving #-}
{-# Language KindSignatures #-}
{-# Language MultiParamTypeClasses #-}
{-# Language PolyKinds #-}
{-# Language RankNTypes #-}
{-# Language RecursiveDo #-}
{-# Language ScopedTypeVariables #-}
{-# Language TemplateHaskell #-}
{-# Language TypeFamilies #-}
{-# Language UndecidableInstances #-}
module Web.Browser.Extension.Simulator where

import Control.Concurrent.MVar
import Control.Lens ((^.))
import Control.Monad
import Control.Monad.Fix
import Control.Monad.IO.Class
import Control.Monad.Primitive
import Control.Monad.Ref
import Control.Monad.Trans
import Control.Monad.Trans.Reader
import Data.Aeson
import Data.Aeson.GADT.TH
import Data.Constraint.Extras
import Data.Constraint.Extras.TH
import Data.Functor.Identity
import Data.Some
import Data.Text (Text)
import JS.Extras.Browser
import qualified JS.Extras.Object as Obj
import Language.Javascript.JSaddle
import Reflex
import Reflex.Dom.Core hiding (Value)
import Reflex.Host.Class
import Reflex.Requester.Tagged

import Web.Browser.Extension.Message
import Web.Browser.Extension.Storage

newtype PageT t pubreq pubrsp m a = PageT
  { unPageT ::
      EventWriterT t [pubreq]
        (ReaderT (Event t [pubrsp]) m) a
  }
  deriving
    ( Functor
    , Applicative
    , DomBuilder t
    , Monad
    , MonadFix
    , MonadHold t
    , MonadIO
#ifndef ghcjs_HOST_OS
    , MonadJSM
#endif
    , MonadRef
    , MonadReflexCreateTrigger t
    , MonadSample t
    -- , MonadTrans
    , NotReady t
    , PostBuild t
    , Prerender js t
    , TriggerEvent t
    , HasDocument
    )

instance (Semigroup req, Adjustable t m, MonadHold t m, MonadFix m) => Adjustable t (PageT t req rsp m) where
  runWithReplace a e = PageT $ runWithReplace (unPageT a) (unPageT <$> e)
  traverseDMapWithKeyWithAdjust f m e = PageT $ traverseDMapWithKeyWithAdjust (\k v -> unPageT $ f k v) m e
  traverseIntMapWithKeyWithAdjust f m e = PageT $ traverseIntMapWithKeyWithAdjust (\k v -> unPageT $ f k v) m e
  traverseDMapWithKeyWithAdjustWithMove f m e = PageT $ traverseDMapWithKeyWithAdjustWithMove (\k v -> unPageT $ f k v) m e

newtype PopupT t req rsp m a = PopupT
  { unPopupT ::
      RequesterT t req rsp m a
  }
  deriving
    ( Functor
    , Applicative
    , DomBuilder t
    , Monad
    , MonadFix
    , MonadHold t
    , MonadIO
#ifndef ghcjs_HOST_OS
    , MonadJSM
#endif
    , MonadRef
    , MonadReflexCreateTrigger t
    , MonadSample t
    -- , MonadTrans
    , NotReady t
    , PostBuild t
    , Prerender js t
    , TriggerEvent t
    , HasDocument
    )

instance (Adjustable t m, MonadHold t m, MonadFix m) => Adjustable t (PopupT t req rsp m) where
  runWithReplace a e = PopupT $ runWithReplace (unPopupT a) (unPopupT <$> e)
  traverseDMapWithKeyWithAdjust f m e = PopupT $ traverseDMapWithKeyWithAdjust (\k v -> unPopupT $ f k v) m e
  traverseIntMapWithKeyWithAdjust f m e = PopupT $ traverseIntMapWithKeyWithAdjust (\k v -> unPopupT $ f k v) m e
  traverseDMapWithKeyWithAdjustWithMove f m e = PopupT $ traverseDMapWithKeyWithAdjustWithMove (\k v -> unPopupT $ f k v) m e

newtype PerformablePopupT m a = PerformablePopupT { runPerformablePopupT :: m a }
  deriving
    ( Functor
    , Applicative
    , DomBuilder t
    , Monad
    , MonadFix
    , MonadHold t
    , MonadIO
#ifndef ghcjs_HOST_OS
    , MonadJSM
#endif
    , MonadRef
    , MonadReflexCreateTrigger t
    , MonadSample t
    -- , MonadTrans
    , NotReady t
    , PostBuild t
    , Prerender js t
    , TriggerEvent t
    , HasDocument
    )

instance (Adjustable t m, MonadHold t m, MonadFix m) => Adjustable t (PerformablePopupT m) where
  runWithReplace a e = PerformablePopupT $ runWithReplace (runPerformablePopupT a) (runPerformablePopupT <$> e)
  traverseDMapWithKeyWithAdjust f m e = PerformablePopupT $ traverseDMapWithKeyWithAdjust (\k v -> runPerformablePopupT $ f k v) m e
  traverseIntMapWithKeyWithAdjust f m e = PerformablePopupT $ traverseIntMapWithKeyWithAdjust (\k v -> runPerformablePopupT $ f k v) m e
  traverseDMapWithKeyWithAdjustWithMove f m e = PerformablePopupT $ traverseDMapWithKeyWithAdjustWithMove (\k v -> runPerformablePopupT $ f k v) m e

instance PerformEvent t m => PerformEvent t (PopupT t request response m) where
  type Performable (PopupT t request response m) = PerformablePopupT (Performable m)
  performEvent = PopupT . performEvent . fmap runPerformablePopupT
  performEvent_ = PopupT . performEvent_ . fmap runPerformablePopupT

newtype BackgroundT t pubreq pubrsp req rsp m a = BackgroundT
  { unBackgroundT
      :: EventWriterT t [TaggedResponse]
            (EventWriterT t [pubrsp]
              (ReaderT (Event t [TaggedRequest], Event t [pubreq]) m))
                a
  }
  deriving
    ( Functor
    , Applicative
    , DomBuilder t
    , Monad
    , MonadFix
    , MonadHold t
    , MonadIO
#ifndef ghcjs_HOST_OS
    , MonadJSM
#endif
    , MonadRef
    , MonadReflexCreateTrigger t
    , MonadSample t
    -- , MonadTrans
    , NotReady t
    , PerformEvent t
    , PostBuild t
    , Prerender js t
    , TriggerEvent t
    , HasDocument
    )

instance (Adjustable t m, MonadHold t m) => Adjustable t (BackgroundT t pubreq pubrsp req rsp m) where
  runWithReplace a e = BackgroundT $ runWithReplace (unBackgroundT a) (unBackgroundT <$> e)
  traverseDMapWithKeyWithAdjust f m e = BackgroundT $ traverseDMapWithKeyWithAdjust (\k v -> unBackgroundT $ f k v) m e
  traverseIntMapWithKeyWithAdjust f m e = BackgroundT $ traverseIntMapWithKeyWithAdjust (\k v -> unBackgroundT $ f k v) m e
  traverseDMapWithKeyWithAdjustWithMove f m e = BackgroundT $ traverseDMapWithKeyWithAdjustWithMove (\k v -> unBackgroundT $ f k v) m e

runPageT
  :: (Monad m, Reflex t)
  => PageT t req rsp m a
  -> Event t [rsp]
  -> m (a, Event t [req])
runPageT pg = runReaderT (runEventWriterT $ unPageT pg)

runPopupT
  :: (Monad m, Reflex t)
  => PopupT t req rsp m a
  -> Event t (RequesterData rsp)
  -> m (a, Event t (RequesterData req))
runPopupT p = runRequesterT (unPopupT p)

runBackgroundT
  :: ( Monad m
     , Reflex t
     )
  => BackgroundT t pubreq pubrsp req rsp m a
  -> Event t [pubreq]
  -> Event t [TaggedRequest]
  -> m ((a, Event t [TaggedResponse]), Event t [pubrsp])
runBackgroundT b popupEvents pageEvents = 
  runReaderT (runEventWriterT $ runEventWriterT $ unBackgroundT b) (pageEvents, popupEvents)

runSimulation
  :: forall t m req rsp pubreq pubrsp a b c.
     ( Monad m
     , Reflex t
     , Has FromJSON req
     , FromJSON (Some req)
     , MonadFix m
     , MonadHold t m
     , forall x. ToJSON (req x)
     , DomBuilder t m
     )
  => Text -- ^ Extension icon src
  -> BackgroundT t pubreq pubrsp req rsp m a
  -> PageT t pubreq pubrsp m b
  -> PopupT t req (Either Text) m c
  -> m (Event t Text)
runSimulation icon bg pg pop = divClass "browser" $ do
  rec (launch, req) <- divClass "title-bar" $ do
        divClass "wm-button-container " $ divClass "wm-buttons" blank
        divClass "address-bar" blank
        divClass "extensions" $ do
          launch <- toggle False <=< fmap (domEvent Click . fst) $ elAttr' "a" ("class" =: "extension-launcher") $
            elAttr "img" ("src" =: icon) blank
          popupOut :: Dynamic t (Event t (RequesterData req)) <- widgetHold (pure never) $ ffor (updated launch) $ \case
            True -> fmap snd $ divClass "extension" $ runPopupT pop rawRsp
            False -> pure never
          pure (launch, switch $ current popupOut)
      (_, pubreq) <- divClass "page" $ runPageT pg pubrsp
      (taggedReq, rawRsp) <- tagRequests req rsp
      ((a, rsp), pubrsp) <- runBackgroundT bg pubreq taggedReq
  pure $ ffor (updated launch) $ \case
    True -> "User opened the extension popup by clicking the icon"
    False -> "User closed the extension popup by clicking the icon"

window, localStorage, setItem, getItem :: JSString
window = "window"
localStorage = "localStorage"
setItem = "setItem"
getItem = "getItem"

instance MonadJSM m => HasStorage (BackgroundT t pubreq pubrsp req rsp m) where
  set o = liftJSM $ do
    localStorage <- jsg window ^. js localStorage
    items <- Obj.fromObject o
    forM_ items $ \(k, v) -> localStorage ^. js2 setItem k v
  get k = liftJSM $ do
    a <- jsg window ^. js localStorage ^. js1 getItem k
    Obj.toMaybe a

instance MonadJSM m => HasStorage (PopupT t req rsp m) where
  set o = liftJSM $ do
    localStorage <- jsg window ^. js localStorage
    items <- Obj.fromObject o
    forM_ items $ \(k, v) -> localStorage ^. js2 setItem k v
  get k = liftJSM $ do
    a <- jsg window ^. js localStorage ^. js1 getItem k
    Obj.toMaybe a

instance MonadJSM m => HasStorage (PerformablePopupT m) where
  set o = liftJSM $ do
    localStorage <- jsg window ^. js localStorage
    items <- Obj.fromObject o
    forM_ items $ \(k, v) -> localStorage ^. js2 setItem k v
  get k = liftJSM $ do
    a <- jsg window ^. js localStorage ^. js1 getItem k
    Obj.toMaybe a

-- instance (PerformEvent t m, MonadJSM m, MonadJSM (Performable m)) => HasOnMessage (BackgroundT t pubreq pubrsp req rsp m) where
--   onMessage f = do
--     (req, _) <- BackgroundT $ lift $ lift ask
--     replies <- performEvent $ ffor req $ \requests -> forM requests $ \r -> do
--       mkTaggedResponse r $ \(Api_Message v) -> liftJSM (f =<< Message <$> toJSVal_aeson v)
--     BackgroundT $ tellEvent $ fmapMaybe rightToMaybe <$> replies

rightToMaybe :: Either a b -> Maybe b
rightToMaybe = \case
  Left {} -> Nothing
  Right a -> Just a

data Api a where
  Api_Message :: Value -> Api (Maybe Value)

deriveJSONGADT ''Api
deriveArgDict ''Api
