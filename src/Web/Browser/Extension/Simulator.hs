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
{-# Language TypeApplications #-}
{-# Language TypeFamilies #-}
{-# Language UndecidableInstances #-}
module Web.Browser.Extension.Simulator where

import Control.Concurrent.MVar
import Data.Proxy
import Control.Lens ((^.))
import Control.Monad
import Control.Monad.Fix
import Control.Monad.IO.Class
import Control.Monad.Primitive
import Control.Monad.Ref
import Control.Monad.Trans
import Control.Monad.Trans.Reader
import Data.Aeson
import qualified Data.Aeson as Aeson
import Data.Aeson.GADT.TH
import Data.Constraint.Extras
import Data.Constraint.Extras.TH
import Data.Constraint.Forall
import Data.Dependent.Sum
import Data.Dependent.Sum.Orphans ()
import Data.Functor.Identity
import Data.Some
import Data.Text (Text)
import JS.Extras.Browser
import qualified JS.Extras.Object as Obj
import Language.Javascript.JSaddle
import Language.Javascript.JSaddle.Native.Internal
import Reflex
import Reflex.Dom.Core hiding (Value)
import Reflex.Host.Class
import Reflex.Requester.Tagged
import Web.Browser.Extension

import Web.Browser.Extension.Message
import Web.Browser.Extension.Storage

newtype PageT t pub m a = PageT
  { unPageT ::
      EventWriterT t [Some pub]
        (ReaderT (Event t [DSum pub Identity]) m) a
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

instance (Adjustable t m, MonadHold t m, MonadFix m) => Adjustable t (PageT t pub m) where
  runWithReplace a e = PageT $ runWithReplace (unPageT a) (unPageT <$> e)
  traverseDMapWithKeyWithAdjust f m e = PageT $ traverseDMapWithKeyWithAdjust (\k v -> unPageT $ f k v) m e
  traverseIntMapWithKeyWithAdjust f m e = PageT $ traverseIntMapWithKeyWithAdjust (\k v -> unPageT $ f k v) m e
  traverseDMapWithKeyWithAdjustWithMove f m e = PageT $ traverseDMapWithKeyWithAdjustWithMove (\k v -> unPageT $ f k v) m e

newtype PopupT t priv m a = PopupT
  { unPopupT ::
      RequesterT t priv (Either Text) m a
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

instance (Adjustable t m, MonadHold t m, MonadFix m) => Adjustable t (PopupT t priv m) where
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

instance PerformEvent t m => PerformEvent t (PopupT t priv m) where
  type Performable (PopupT t priv m) = PerformablePopupT (Performable m)
  performEvent = PopupT . performEvent . fmap runPerformablePopupT
  performEvent_ = PopupT . performEvent_ . fmap runPerformablePopupT

newtype BackgroundT t pub priv m a = BackgroundT
  { unBackgroundT
      :: EventWriterT t [TaggedResponse]
            (EventWriterT t [DSum pub Identity]
              (ReaderT (Event t [TaggedRequest], Event t [Some pub]) m))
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

instance (Adjustable t m, MonadHold t m) => Adjustable t (BackgroundT t pub priv m) where
  runWithReplace a e = BackgroundT $ runWithReplace (unBackgroundT a) (unBackgroundT <$> e)
  traverseDMapWithKeyWithAdjust f m e = BackgroundT $ traverseDMapWithKeyWithAdjust (\k v -> unBackgroundT $ f k v) m e
  traverseIntMapWithKeyWithAdjust f m e = BackgroundT $ traverseIntMapWithKeyWithAdjust (\k v -> unBackgroundT $ f k v) m e
  traverseDMapWithKeyWithAdjustWithMove f m e = BackgroundT $ traverseDMapWithKeyWithAdjustWithMove (\k v -> unBackgroundT $ f k v) m e

runPageT
  :: (Monad m, Reflex t)
  => PageT t pub m a
  -> Event t [DSum pub Identity]
  -> m (a, Event t [Some pub])
runPageT pg = runReaderT (runEventWriterT $ unPageT pg)

runPopupT
  :: (Monad m, Reflex t)
  => PopupT t priv m a
  -> Event t (RequesterData (Either Text))
  -> m (a, Event t (RequesterData priv))
runPopupT p = runRequesterT (unPopupT p)

runBackgroundT
  :: ( Monad m
     , Reflex t
     , Extension pub priv
     )
  => BackgroundT t pub priv m a
  -> Event t [Some pub]
  -> Event t [TaggedRequest]
  -> m ((a, Event t [TaggedResponse]), Event t [DSum pub Identity])
runBackgroundT b popupEvents pageEvents = 
  runReaderT (runEventWriterT $ runEventWriterT $ unBackgroundT b) (pageEvents, popupEvents)

runSimulation
  :: forall t pub priv m a b c.
     ( Monad m
     , Reflex t
     , MonadFix m
     , MonadHold t m
     , DomBuilder t m
     , Extension pub priv
     )
  => Text -- ^ Extension icon src
  -> BackgroundT t pub priv m a
  -> PageT t pub m b
  -> PopupT t priv m c
  -> m (Event t Text)
runSimulation icon bg pg pop = divClass "browser" $ do
  rec (launch, req) <- divClass "title-bar" $ do
        divClass "wm-button-container " $ divClass "wm-buttons" blank
        divClass "address-bar" blank
        divClass "extensions" $ do
          launch <- toggle False <=< fmap (domEvent Click . fst) $ elAttr' "a" ("class" =: "extension-launcher") $
            elAttr "img" ("src" =: icon) blank
          popupOut <- widgetHold (pure never) $ ffor (updated launch) $ \case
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

instance MonadJSM m => HasStorage (BackgroundT t pub priv m) where
  set o = liftJSM $ do
    localStorage <- jsg window ^. js localStorage
    items <- Obj.fromObject o
    forM_ items $ \(k, v) -> localStorage ^. js2 setItem k v
  get k = liftJSM $ do
    a <- jsg window ^. js localStorage ^. js1 getItem k
    Obj.toMaybe a

instance MonadJSM m => HasStorage (PopupT t priv m) where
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

instance (Monad m, MonadJSM (Performable m), PerformEvent t m, Extension pub priv) => HasOnMessage pub priv (BackgroundT t pub priv m) where
  onMessage f = do
    (req, pubreq) <- BackgroundT $ lift $ lift ask
    replies <- performEvent $ ffor req $ \requests -> forM requests $ \r -> liftJSM $
      mkTaggedResponse r $ \(v :: priv a) ->
        f (ExtensionRequests_Internal v :: ExtensionRequests pub priv a)
    BackgroundT $ tellEvent $ fmapMaybe rightToMaybe <$> replies -- TODO
    pubreplies <- performEvent $ ffor pubreq $ \requests -> forM requests $ \(Some (r :: pub a)) -> liftJSM $ do
      x <- f (ExtensionRequests_Public r :: ExtensionRequests pub priv a)
      pure $ r :=> Identity x
    BackgroundT $ lift $ tellEvent pubreplies

instance (Reflex t, Monad m) => HasSendMessage t priv (PopupT t priv m) where
  sendMessage (msg :: Event t (priv a)) = PopupT $ requesting msg

rightToMaybe :: Either a b -> Maybe b
rightToMaybe = \case
  Left {} -> Nothing
  Right a -> Just a
