{-|
  Description:
    Simulate a browser extension.
-}
{-# Language CPP #-}
{-# Language PolyKinds #-}
{-# Language UndecidableInstances #-}
module Web.Browser.Extension.Simulator
  (
  -- * Running the simulator
    runSimulation
  -- * The test client webpage
  , PageT(..)
  , runPageT
  -- * Extension popup
  , PopupT(..)
  , runPopupT
  , PerformablePopupT(..)
  -- * Extension background script
  , BackgroundT(..)
  , runBackgroundT
  )
  where

import Prelude hiding (log)

import Control.Lens ((^.))
import Control.Monad
import Control.Monad.Fix
import Control.Monad.FreshId
import Control.Monad.IO.Class
import Control.Monad.Ref
import Control.Monad.Trans
import Control.Monad.Trans.Reader
import Data.Dependent.Sum
import Data.Dependent.Sum.Orphans ()
import Data.Functor.Identity
import qualified Data.Map as Map
import Data.Semigroup (First(..))
import Data.Some
import qualified Data.Text as T
import Data.Text (Text)
import Data.Time
import GHCJS.DOM.Element
import qualified JS.Extras.JSON as JSON
import qualified JS.Extras.Object as Obj
import Language.Javascript.JSaddle
import Reflex
import Reflex.Dom.Core hiding (Value)
import Reflex.Host.Class
import Reflex.Requester.Tagged
import Web.Browser.Extension
import Web.Browser.Extension.Log
import Web.Browser.Extension.Message
import Web.Browser.Extension.Popup
import Web.Browser.Extension.Storage

-- | Represents a webpage that wants to communicate with a browser extension.
-- This isn't technically part of the extension, but is useful for testing.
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
    , NotReady t
    , PostBuild t
    , Prerender js t
    , TriggerEvent t
    , HasDocument
    )

instance MonadTrans (PageT t pub) where
  lift = PageT . lift . lift

instance (Adjustable t m, MonadHold t m, MonadFix m) => Adjustable t (PageT t pub m) where
  runWithReplace a e = PageT $ runWithReplace (unPageT a) (unPageT <$> e)
  traverseDMapWithKeyWithAdjust f m e = PageT $ traverseDMapWithKeyWithAdjust (\k v -> unPageT $ f k v) m e
  traverseIntMapWithKeyWithAdjust f m e = PageT $ traverseIntMapWithKeyWithAdjust (\k v -> unPageT $ f k v) m e
  traverseDMapWithKeyWithAdjustWithMove f m e = PageT $ traverseDMapWithKeyWithAdjustWithMove (\k v -> unPageT $ f k v) m e

instance (Monad m, HasLog t m) => HasLog t (PageT t pub m)

-- | The popup that opens when a user clicks the extension icon. It
-- communicates with the background script using the internal/private api.
newtype PopupT t priv m a = PopupT
  { unPopupT ::
      ReaderT (Maybe FreshId) (RequesterT t priv (Either Text) m) a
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
    , NotReady t
    , PostBuild t
    , Prerender js t
    , TriggerEvent t
    , HasDocument
    )

instance MonadTrans (PopupT t priv) where
  lift = PopupT . lift . lift

instance (Adjustable t m, MonadHold t m, MonadFix m) => Adjustable t (PopupT t priv m) where
  runWithReplace a e = PopupT $ runWithReplace (unPopupT a) (unPopupT <$> e)
  traverseDMapWithKeyWithAdjust f m e = PopupT $ traverseDMapWithKeyWithAdjust (\k v -> unPopupT $ f k v) m e
  traverseIntMapWithKeyWithAdjust f m e = PopupT $ traverseIntMapWithKeyWithAdjust (\k v -> unPopupT $ f k v) m e
  traverseDMapWithKeyWithAdjustWithMove f m e = PopupT $ traverseDMapWithKeyWithAdjustWithMove (\k v -> unPopupT $ f k v) m e

instance (Monad m, HasLog t m) => HasLog t (PopupT t priv m)

-- | Wrapper for 'PopupT's 'Performable' instance, allowing us to select a
-- particular implementation for extension-specific functionality in
-- 'performEvent' contexts.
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
    , NotReady t
    , PostBuild t
    , Prerender js t
    , TriggerEvent t
    , HasDocument
    , PerformEvent t
    )

instance MonadTrans PerformablePopupT where
  lift = PerformablePopupT

instance (Adjustable t m, MonadHold t m, MonadFix m) => Adjustable t (PerformablePopupT m) where
  runWithReplace a e = PerformablePopupT $ runWithReplace (runPerformablePopupT a) (runPerformablePopupT <$> e)
  traverseDMapWithKeyWithAdjust f m e = PerformablePopupT $ traverseDMapWithKeyWithAdjust (\k v -> runPerformablePopupT $ f k v) m e
  traverseIntMapWithKeyWithAdjust f m e = PerformablePopupT $ traverseIntMapWithKeyWithAdjust (\k v -> runPerformablePopupT $ f k v) m e
  traverseDMapWithKeyWithAdjustWithMove f m e = PerformablePopupT $ traverseDMapWithKeyWithAdjustWithMove (\k v -> runPerformablePopupT $ f k v) m e

instance PerformEvent t m => PerformEvent t (PopupT t priv m) where
  type Performable (PopupT t priv m) = PerformablePopupT (Performable m)
  performEvent = PopupT . lift . performEvent . fmap runPerformablePopupT
  performEvent_ = PopupT . lift . performEvent_ . fmap runPerformablePopupT

instance (Monad m, HasLog t m) => HasLog t (PerformablePopupT m)

-- | The background script, which handles both the public and private messaging
-- apis.
newtype BackgroundT t pub priv m a = BackgroundT
  { unBackgroundT ::
      EventWriterT t (First (Maybe FreshId))
        (EventWriterT t [TaggedResponse]
          (EventWriterT t [DSum pub Identity]
            (ReaderT (Event t [TaggedRequest], Event t [Some pub]) (FreshIdT m))))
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
    , NotReady t
    , PerformEvent t
    , PostBuild t
    , Prerender js t
    , TriggerEvent t
    , HasDocument
    )

instance MonadTrans (BackgroundT t pub priv) where
  lift = BackgroundT . lift . lift . lift . lift . lift

instance (Adjustable t m, MonadHold t m) => Adjustable t (BackgroundT t pub priv m) where
  runWithReplace a e = BackgroundT $ runWithReplace (unBackgroundT a) (unBackgroundT <$> e)
  traverseDMapWithKeyWithAdjust f m e = BackgroundT $ traverseDMapWithKeyWithAdjust (\k v -> unBackgroundT $ f k v) m e
  traverseIntMapWithKeyWithAdjust f m e = BackgroundT $ traverseIntMapWithKeyWithAdjust (\k v -> unBackgroundT $ f k v) m e
  traverseDMapWithKeyWithAdjustWithMove f m e = BackgroundT $ traverseDMapWithKeyWithAdjustWithMove (\k v -> unBackgroundT $ f k v) m e

instance (Monad m, HasLog t m) => HasLog t (BackgroundT t pub priv m)

-- | Run the simulated test page
runPageT
  :: (Monad m, Reflex t)
  => PageT t pub m a
  -> Event t [DSum pub Identity]
  -> m (a, Event t [Some pub])
runPageT pg = runReaderT (runEventWriterT $ unPageT pg)

-- | Run the simulated popup
runPopupT
  :: (Monad m, Reflex t)
  => Maybe FreshId
  -> PopupT t priv m a
  -> Event t (RequesterData (Either Text))
  -> m (a, Event t (RequesterData priv))
runPopupT mfid p = runRequesterT (runReaderT (unPopupT p) mfid)

-- | Run the simulated background script
runBackgroundT
  :: ( MonadIO m
     , Reflex t
     , Extension pub priv
     )
  => BackgroundT t pub priv m a
  -> Event t [Some pub]
  -> Event t [TaggedRequest]
  -> m (((a, Event t (First (Maybe FreshId))), Event t [TaggedResponse]), Event t [DSum pub Identity])
runBackgroundT b popupEvents pageEvents =
  runFreshIdT $ runReaderT (runEventWriterT $ runEventWriterT $ runEventWriterT $ unBackgroundT b) (pageEvents, popupEvents)

-- | Run the browser extension simulator
runSimulation
  :: ( MonadIO m
     , Reflex t
     , MonadFix m
     , MonadHold t m
     , DomBuilder t m
     , Extension pub priv
     , PerformEvent t m
     , MonadIO (Performable m)
     , DomRenderHook t m
     , IsElement (RawElement (DomBuilderSpace m))
     )
  => Text -- ^ Extension icon src
  -> BackgroundT t pub priv (Logger t m) a
  -> PageT t pub (Logger t m) b
  -> PopupT t priv (Logger t m) c
  -> m ()
runSimulation icon bg pg pop = divClass "bx-container" $ do
  (_, simEvent) <- runLogger $ divClass "bx-browser" $ do
    rec req <- divClass "bx-title-bar" $ do
          divClass "bx-wm-button-container " $ divClass "bx-wm-buttons" blank
          divClass "bx-address-bar" blank
          divClass "bx-extensions" $ do
            launch <- toggle False <=< fmap (domEvent Click . fst) $ elAttr' "a" ("class" =: "bx-extension-launcher") $
              elAttr "img" ("src" =: icon) blank
            let popups = leftmost
                  [ ffor (updated launch) $ \case
                      True -> Right Nothing
                      False -> Left ()
                  , Right . getFirst <$> popupReq
                  ]
            info $ fforMaybe popups $ \case
              Left () -> Just "Popup closed"
              _ -> Nothing
            popupOut <- widgetHold (pure never) $ ffor popups $ \case
              Left () -> pure never
              Right mfid ->
                let extclass = case mfid of
                      Nothing -> "bx-extension"
                      Just _ -> "bx-extension-popup"
                in fmap snd $ divClass extclass $ runPopupT mfid pop rawRsp
            pure $ switch $ current popupOut
        (_, pubreq) <- divClass "bx-page" $ runPageT pg pubrsp
        (taggedReq, rawRsp) <- tagRequests req rsp
        (((_, popupReq), rsp), pubrsp) <- runBackgroundT bg pubreq taggedReq
    pure ()
  rec (logContainer, _) <- elAttr' "div" ("class" =: "bx-log") $ do
        stampedEvents <- performEvent $ ffor simEvent $ \e -> do
          t <- liftIO getCurrentTime
          pure $ Map.singleton t $ Just e
        let renderHook container domAction = do
              result <- domAction
              h <- getScrollHeight $ _element_raw container
              setScrollTop (_element_raw container) h
              return result
        _ <- withRenderHook (renderHook logContainer) $
          listHoldWithKey Map.empty stampedEvents $ \k v ->
            forM_ v $ \msg -> divClass "bx-log-entry" $ do
              timestamp k
              elClass "span" "bx-log-message" $ text $ displayWithLevel msg
        pure ()
  pure ()
  where
    timestamp t = elClass "span" "bx-timestamp" $
      text $ T.pack $ formatTime defaultTimeLocale "%R" t

window, localStorage, setItem, getItem :: JSString
window = "window"
localStorage = "localStorage"
setItem = "setItem"
getItem = "getItem"

instance MonadJSM m => HasStorage (BackgroundT t pub priv m) where
  set o = liftJSM $ do
    ls <- jsg window ^. js localStorage
    items <- Obj.fromObject o
    forM_ items $ \(k, v) -> do
      v' <- JSON.stringify v
      ls ^. js2 setItem k v'
  get k = liftJSM $ do
    a <- jsg window ^. js localStorage ^. js1 getItem k
    Obj.toMaybe =<< JSON.parse a

instance MonadJSM m => HasStorage (PopupT t priv m) where
  set o = liftJSM $ do
    ls <- jsg window ^. js localStorage
    items <- Obj.fromObject o
    forM_ items $ \(k, v) -> do
      v' <- JSON.stringify v
      ls ^. js2 setItem k v'
  get k = liftJSM $ do
    a <- jsg window ^. js localStorage ^. js1 getItem k
    Obj.toMaybe =<< JSON.parse a

instance MonadJSM m => HasStorage (PerformablePopupT m) where
  set o = liftJSM $ do
    ls <- jsg window ^. js localStorage
    items <- Obj.fromObject o
    forM_ items $ \(k, v) -> do
      v' <- JSON.stringify v
      ls ^. js2 setItem k v'
  get k = liftJSM $ do
    a <- jsg window ^. js localStorage ^. js1 getItem k
    Obj.toMaybe =<< JSON.parse a

instance (Monad m, MonadJSM (Performable m), PerformEvent t m, Extension pub priv)
  => HasOnMessage t pub priv (BackgroundT t pub priv m) where
  onMessage f = do
    (req, pubreq) <- BackgroundT $ lift $ lift $ lift ask
    replies <- performEvent $ ffor req $ \requests -> forM requests $ \r ->
      mkTaggedResponse r $ \(v :: priv a) ->
        f (Requests_Internal v :: Requests pub priv a)
    BackgroundT $ lift $ tellEvent $ fmapMaybe (fmap snd . rightToMaybe) <$> replies
    pubreplies <- performEvent $ ffor pubreq $ \requests -> forM requests $ \(Some (r :: pub a)) -> do
      (a, x) <- f (Requests_Public r :: Requests pub priv a)
      pure $ (a, r :=> Identity x)
    BackgroundT $ lift $ lift $ tellEvent $ fmap (fmap snd) pubreplies
    pure $ mergeWith (<>)
      [ fmapMaybe (fmap fst . rightToMaybe) <$> replies
      , fmap fst <$> pubreplies
      ]


instance (Reflex t, Monad m) => HasSendMessage t priv (PopupT t priv m) where
  sendMessage (msg :: Event t (priv a)) = PopupT $ requesting msg

rightToMaybe :: Either a b -> Maybe b
rightToMaybe = \case
  Left {} -> Nothing
  Right a -> Just a

instance (Reflex t, Monad m) => RequestPopup t (BackgroundT t pub priv m) where
  requestPopup f = BackgroundT $ tellEvent $ First <$> f

instance Monad m => HasPopupId (PopupT t priv m) where
  askPopupId = PopupT ask
