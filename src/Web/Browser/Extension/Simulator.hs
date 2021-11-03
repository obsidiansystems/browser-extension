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

import Control.Lens ((^.))
import Control.Monad
import Control.Monad.Fix
import Control.Monad.IO.Class
import Control.Monad.Ref
import Control.Monad.Trans
import Control.Monad.Trans.Reader
import Data.Dependent.Sum
import Data.Dependent.Sum.Orphans ()
import Data.Functor.Identity
import Data.Some
import qualified Data.Text as T
import Data.Text (Text)
import qualified JS.Extras.Object as Obj
import JS.Extras.Window
import Language.Javascript.JSaddle
import Reflex
import Reflex.Dom.Core hiding (Value)
import Reflex.Host.Class
import Reflex.Requester.Tagged
import Web.Browser.Extension

import Web.Browser.Extension.Message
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

instance (Adjustable t m, MonadHold t m, MonadFix m) => Adjustable t (PageT t pub m) where
  runWithReplace a e = PageT $ runWithReplace (unPageT a) (unPageT <$> e)
  traverseDMapWithKeyWithAdjust f m e = PageT $ traverseDMapWithKeyWithAdjust (\k v -> unPageT $ f k v) m e
  traverseIntMapWithKeyWithAdjust f m e = PageT $ traverseIntMapWithKeyWithAdjust (\k v -> unPageT $ f k v) m e
  traverseDMapWithKeyWithAdjustWithMove f m e = PageT $ traverseDMapWithKeyWithAdjustWithMove (\k v -> unPageT $ f k v) m e

-- | The popup that opens when a user clicks the extension icon. It
-- communicates with the background script using the internal/private api.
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

-- | The background script, which handles both the public and private messaging apis.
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
  => PopupT t priv m a
  -> Event t (RequesterData (Either Text))
  -> m (a, Event t (RequesterData priv))
runPopupT p = runRequesterT (unPopupT p)

-- | Run the simulated background script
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

-- | Run the browser extension simulator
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
  rec (popupToggle, req) <- divClass "title-bar" $ do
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
      ((_, rsp), pubrsp) <- runBackgroundT bg pubreq taggedReq
  pure $ ffor (updated popupToggle) $ \case
    True -> "User opened the extension popup by clicking the icon"
    False -> "User closed the extension popup by clicking the icon"

window, localStorage, setItem, getItem, open :: JSString
window = "window"
localStorage = "localStorage"
setItem = "setItem"
getItem = "getItem"
open = "open"

instance MonadJSM m => HasStorage (BackgroundT t pub priv m) where
  set o = liftJSM $ do
    ls <- jsg window ^. js localStorage
    items <- Obj.fromObject o
    forM_ items $ \(k, v) -> ls ^. js2 setItem k v
  get k = liftJSM $ do
    a <- jsg window ^. js localStorage ^. js1 getItem k
    Obj.toMaybe a

instance MonadJSM m => HasStorage (PopupT t priv m) where
  set o = liftJSM $ do
    ls <- jsg window ^. js localStorage
    items <- Obj.fromObject o
    forM_ items $ \(k, v) -> ls ^. js2 setItem k v
  get k = liftJSM $ do
    a <- jsg window ^. js localStorage ^. js1 getItem k
    Obj.toMaybe a

instance MonadJSM m => HasStorage (PerformablePopupT m) where
  set o = liftJSM $ do
    ls <- jsg window ^. js localStorage
    items <- Obj.fromObject o
    forM_ items $ \(k, v) -> ls ^. js2 setItem k v
  get k = liftJSM $ do
    a <- jsg window ^. js localStorage ^. js1 getItem k
    Obj.toMaybe a

instance (Monad m, MonadJSM (Performable m), PerformEvent t m, Extension pub priv) => HasOnMessage pub priv (BackgroundT t pub priv m) where
  onMessage f = do
    (req, pubreq) <- BackgroundT $ lift $ lift ask
    replies <- performEvent $ ffor req $ \requests -> forM requests $ \r -> liftJSM $
      mkTaggedResponse r $ \(v :: priv a) ->
        f (Requests_Internal v :: Requests pub priv a)
    BackgroundT $ tellEvent $ fmapMaybe rightToMaybe <$> replies
    pubreplies <- performEvent $ ffor pubreq $ \requests -> forM requests $ \(Some (r :: pub a)) -> liftJSM $ do
      x <- f (Requests_Public r :: Requests pub priv a)
      pure $ r :=> Identity x
    BackgroundT $ lift $ tellEvent pubreplies

instance (Reflex t, Monad m) => HasSendMessage t priv (PopupT t priv m) where
  sendMessage (msg :: Event t (priv a)) = PopupT $ requesting msg

instance (MonadJSM m) => HasCreateWindow (BackgroundT t pub priv m) where
  createWindow w = do
    let features = toJSString $ T.intercalate ","
          [ "height=" <> T.pack (show $ _windowSpec_height w)
          , "width=" <> T.pack (show $ _windowSpec_width w)
          , case _windowSpec_type w of
              WindowType_Normal -> "menubar,toolbar,location,status,resizable,scrollbars"
              WindowType_Popup -> "menubar=no,toolbar=no,location=no,status=no,resizable=no,scrollbars=no"
          ]
    liftJSM $ void $ jsg window ^. js3 open (_windowSpec_url w) (_windowSpec_name w) features

rightToMaybe :: Either a b -> Maybe b
rightToMaybe = \case
  Left {} -> Nothing
  Right a -> Just a
