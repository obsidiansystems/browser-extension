{-|
  Description:
    Simulate a browser extension.
-}
{-# Language CPP #-}
{-# Language PolyKinds #-}
{-# Language TupleSections #-}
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
  -- * Extension background script
  , BackgroundT(..)
  , runBackgroundT
  -- * Utilities for wiring up requests
  , Caller(..)
  , Responder(..)
  , Switchboard(..)
  , defaultSwitchboard
  , switchboard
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
import Data.GADT.Compare
import Data.IORef
import qualified Data.Map as Map
import Data.Semigroup (First(..))
import Data.Some
import qualified Data.Text as T
import Data.Text (Text)
import Data.Time
import GHCJS.DOM.Element
import qualified JS.Extras.JSON as JSON
import qualified JS.Extras.Object as Obj
import JS.Extras.Window
import Language.Javascript.JSaddle hiding (call)
import Reflex
import Reflex.Dom.Core hiding (Value)
import Reflex.Host.Class
import Unsafe.Coerce
import Web.Browser.Extension
import Web.Browser.Extension.Log
import Web.Browser.Extension.Message
import Web.Browser.Extension.Popup
import Web.Browser.Extension.Storage
import Web.Browser.Extension.Install

-- | Represents a webpage that wants to communicate with a browser extension.
-- This isn't technically part of the extension, but is useful for testing.
newtype PageT (t :: *) pub m a = PageT
  { unPageT :: ReaderT (Caller t pub) m a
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
    , Prerender t
    , TriggerEvent t
    , HasDocument
    , PerformEvent t
    )

instance MonadTrans (PageT t pub) where
  lift = PageT . lift

instance (Adjustable t m, MonadHold t m, MonadFix m) => Adjustable t (PageT t pub m) where
  runWithReplace a e = PageT $ runWithReplace (unPageT a) (unPageT <$> e)
  traverseDMapWithKeyWithAdjust f m e = PageT $ traverseDMapWithKeyWithAdjust (\k v -> unPageT $ f k v) m e
  traverseIntMapWithKeyWithAdjust f m e = PageT $ traverseIntMapWithKeyWithAdjust (\k v -> unPageT $ f k v) m e
  traverseDMapWithKeyWithAdjustWithMove f m e = PageT $ traverseDMapWithKeyWithAdjustWithMove (\k v -> unPageT $ f k v) m e

instance (Monad m, HasLog t m) => HasLog t (PageT t pub m)

-- | The popup that opens when a user clicks the extension icon. It
-- communicates with the background script using the internal/private api.
newtype PopupT (t :: *) priv m a = PopupT
  { unPopupT ::
      ReaderT (Maybe PopupId) (ReaderT (Caller t priv) m) a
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
    , Prerender t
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

instance PerformEvent t m => PerformEvent t (PopupT t priv m) where
  type Performable (PopupT t priv m) = PopupT t priv (Performable m)
  performEvent e = PopupT $ do
    a <- ask
    b <- lift ask
    lift $ lift $ performEvent $ flip runReaderT b . flip runReaderT a . unPopupT <$> e
  performEvent_ e = PopupT $ do
    a <- ask
    b <- lift ask
    lift $ lift $ performEvent_ $ flip runReaderT b . flip runReaderT a . unPopupT <$> e

-- | An event trigger used to send a request and an event stream of responses
-- received. The ids are used to match up responses with requests.
data Caller t req = Caller
  { _caller_nextId     :: IO Int
  , _caller_call       :: ((Int, Some req) -> IO ())
  , _caller_responses  :: Event t (Int, DSum req Identity)
  , _caller_triggerUpd :: InstallEvent -> IO ()
    -- ^ Trigger the install event in the background script.
  }

-- | An event of requests and a trigger to call to send responses.
data Responder t req = Responder
  { _responder_receive :: Event t (Int, Some req)
  , _responder_respond :: ((Int, DSum req Identity) -> IO ())
  }

-- | A record of arguments for the 'switchboard' function. This is used
-- to pass in data that must be available, in a consistent manner, to
-- both 'Caller's and 'Responder's.
data Switchboard t m req = Switchboard
  { _switchboard_triggerUpd :: InstallEvent -> IO ()
    -- ^ I/O action which is called by the 'PageT' instance to trigger
    -- 'OnInstalled' handlers in the 'BackgroundT' script.
    -- This ends up as '_caller_triggerUpd'.
  }

-- | Default 'Switchboard' parameters.
defaultSwitchboard :: Switchboard t m req
defaultSwitchboard = Switchboard (\_ -> pure ())

-- | Creates a pair of events and their triggers and wires them to
-- create a paired Caller and Responder. Since 'Caller's can trigger
-- 'OnInstalled' handlers on the background script, 'switchboard' must
-- also have knowledge of that trigger.
switchboard
  :: (MonadIO m, TriggerEvent t m)
  => Switchboard t m req
  -- ^ Trigger an 'OnInstalled' event. It's entirely acceptable to pass
  -- @const (pure ())@ or the like here.
  -> m (Caller t req, Responder t req)
switchboard params = do
  n <- liftIO $ newIORef 0
  let nextId = atomicModifyIORef' n (\x -> (x+1, x))
  (receive, call) <- newTriggerEvent
  (responses, respond) <- newTriggerEvent
  pure $ (Caller nextId call responses (_switchboard_triggerUpd params), Responder receive respond)

-- | The background script, which handles both the public and private messaging
-- apis.
newtype BackgroundT t pub priv m a = BackgroundT
  { unBackgroundT ::
      EventWriterT t (First (Maybe PopupId))
        (ReaderT (Responder t pub)
          (ReaderT (Responder t priv)
            (ReaderT (Event t InstallEvent)
              (FreshIdT m))))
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
    , PostBuild t
    , Prerender t
    , TriggerEvent t
    , HasDocument
    )

instance (MonadHold t m, PerformEvent t m) => PerformEvent t (BackgroundT t pub priv m) where
  type Performable (BackgroundT t pub priv m) = BackgroundT t pub priv (Performable m)
  performEvent e = BackgroundT $ do
    a <- lift ask
    b <- lift $ lift ask
    i <- lift $ lift $ lift ask
    fid <- lift $ lift $ lift $ lift $ FreshIdT ask
    c <- lift $ lift $ lift $ lift $ lift $ performEvent $ fmap (flip runReaderT fid . unFreshIdT . flip runReaderT i . flip runReaderT b . flip runReaderT a . runEventWriterT . unBackgroundT) e
    x <- fmap switch $ hold never $ snd <$> c
    tellEvent x
    pure $ fst <$> c
  performEvent_ e = void $ performEvent e

instance MonadTrans (BackgroundT t pub priv) where
  lift = BackgroundT . lift . lift . lift . lift . lift

instance (Adjustable t m, MonadHold t m) => Adjustable t (BackgroundT t pub priv m) where
  runWithReplace a e = BackgroundT $ runWithReplace (unBackgroundT a) (unBackgroundT <$> e)
  traverseDMapWithKeyWithAdjust f m e = BackgroundT $ traverseDMapWithKeyWithAdjust (\k v -> unBackgroundT $ f k v) m e
  traverseIntMapWithKeyWithAdjust f m e = BackgroundT $ traverseIntMapWithKeyWithAdjust (\k v -> unBackgroundT $ f k v) m e
  traverseDMapWithKeyWithAdjustWithMove f m e = BackgroundT $ traverseDMapWithKeyWithAdjustWithMove (\k v -> unBackgroundT $ f k v) m e

instance (Monad m, HasLog t m) => HasLog t (BackgroundT t pub priv m)

instance (MonadIO m) => MonadFreshId (BackgroundT t  pub priv m) where
  getNextFreshId = BackgroundT $ lift $ lift getNextFreshId

-- | Run the simulated test page
runPageT
  :: (Monad m, Reflex t)
  => PageT t pub m a
  -> Caller t pub
  -> m a
runPageT pg = runReaderT (unPageT pg)

-- | Run the simulated popup
runPopupT
  :: (Monad m, Reflex t)
  => Maybe PopupId
  -> Caller t priv
  -> PopupT t priv m a
  -> m a
runPopupT mfid caller p = runReaderT (runReaderT (unPopupT p) mfid) caller

-- | Run the simulated background script
runBackgroundT
  :: ( MonadIO m
     , Reflex t
     , Extension pub priv
     )
  => BackgroundT t pub priv m a
  -> Responder t pub
  -> Responder t priv
  -> Event t InstallEvent
  -> m (a, Event t (First (Maybe PopupId)))
runBackgroundT b pub priv ins =
  runFreshIdT (runReaderT (runReaderT (runReaderT (runEventWriterT $ unBackgroundT b) pub) priv) ins)

-- | Run the browser extension simulator. The simulator supports
-- simulating an extension's background script, simulating a page, and
-- simulating popups.
--
-- The 'PageT' monad transformer emulates the communication interface
-- between an extension and a random webpage; Thus, it can send public
-- messages to the extension (through the 'Caller' interface). Since the
-- 'PageT' is the "frontend" of the simulator, it /also/ supports
-- triggering 'OnInstalled' events on the background script. __Note that
-- webpages can not do this__ in a "production environment"; This extra
-- functionality is only for debugging 'OnInstalled' listeners.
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
     , TriggerEvent t m
     )
  => Text -- ^ Extension icon src
  -> BackgroundT t pub priv (Logger t m) a
  -> PageT t pub (Logger t m) b
  -> PopupT t priv (Logger t m) c
  -> m ()
runSimulation icon bg pg pop = divClass "bx-container" $ do
  (installed, triggerInst) <- newTriggerEvent

  let
    -- GHC doesn't generalise this 'let' by default even though nothing
    -- constrains t, m, a.
    sbparams :: Switchboard t m a
    sbparams = defaultSwitchboard{ _switchboard_triggerUpd = triggerInst }

  (pubCaller, pubResponder) <- switchboard sbparams
  (privCaller, privResponder) <- switchboard sbparams

  (_, simEvent) <- runLogger $ divClass "bx-browser" $ do
    rec divClass "bx-title-bar" $ do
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
            widgetHold_ blank $ ffor popups $ \case
              Left () -> blank
              Right mfid ->
                let extclass = case mfid of
                      Nothing -> "bx-extension"
                      Just _ -> "bx-extension-popup"
                in divClass extclass $ void $ runPopupT mfid privCaller pop
        _ <- divClass "bx-page" $ runPageT pg pubCaller
        (_, popupReq) <- runBackgroundT bg pubResponder privResponder installed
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
  set = liftJSM . setLocalStorage
  get = liftJSM . getLocalStorage
  clear = liftJSM clearLocalStorage

instance Monad m => HasExplicitStorage (BackgroundT t pub priv m) where
  askStorage = pure $ Storage setLocalStorage getLocalStorage clearLocalStorage

instance Monad m => OnInstalled t (BackgroundT t pub priv m) where
  getOnInstalled = BackgroundT $ lift $ lift $ lift ask

getLocalStorage :: JSString -> JSM (Maybe JSVal)
getLocalStorage k = do
  a <- jsg window ^. js localStorage ^. js1 getItem k
  Obj.toMaybe =<< JSON.parse a

setLocalStorage :: Object -> JSM ()
setLocalStorage o = do
  ls <- jsg window ^. js localStorage
  items <- Obj.fromObject o
  forM_ items $ \(k, v) -> do
    v' <- JSON.stringify v
    ls ^. js2 setItem k v'

clearLocalStorage :: JSM ()
clearLocalStorage = do
  void $ jsg window ^. js localStorage . js0 ("clear"::JSString)

instance MonadJSM m => HasStorage (PopupT t priv m) where
  set = liftJSM . setLocalStorage
  get = liftJSM . getLocalStorage
  clear = liftJSM clearLocalStorage

instance Monad m => HasExplicitStorage (PopupT t priv m) where
  askStorage = pure $ Storage setLocalStorage getLocalStorage clearLocalStorage

instance
  ( MonadJSM (Performable m)
  , PerformEvent t m
  , Extension pub priv
  , MonadHold t m
  , MonadFix m
  , GCompare pub
  , GCompare priv
  )
  => HasPrivateHandler t priv (BackgroundT t pub priv m) where
  onPrivateMessage f = do
    r <- BackgroundT $ lift $ lift ask
    onMessage r f

instance
  ( MonadJSM (Performable m)
  , PerformEvent t m
  , Extension pub priv
  , MonadHold t m
  , MonadFix m
  , GCompare pub
  , GCompare priv
  )
  => HasPublicHandler t pub (BackgroundT t pub priv m) where
  onPublicMessage f = do
    r <- BackgroundT $ lift ask
    onMessage r f

onMessage
  :: ( MonadJSM (Performable m)
     , PerformEvent t m
     , MonadHold t m
     , MonadFix m
     , GCompare req
     )
  => Responder t req -> (forall p. Traversable p => Event t (p (Message req)) -> m (Event t (p (DSum req Identity)))) -> m ()
onMessage (Responder rcv send) f = do
  rsp <- f $ fmap (Message (newMessageSender jsNull)) <$> rcv
  performEvent_ $ liftIO . send <$> rsp

sendMessage'
  :: ( PerformEvent t m
     , MonadIO m
     , MonadIO (Performable m)
     , Reflex t
     )
  => Caller t req
  -> Event t (req a)
  -> m (Event t (Either Text a))
sendMessage' (Caller nextId call responses _) msg = do
  n <- liftIO nextId
  performEvent_ $ liftIO . call . (,) n . Some <$> msg
  pure $ fforMaybe responses $ \(n', _ :=> Identity v) -> if n' == n then Just (Right $ unsafeCoerce v) else Nothing -- This unsafeCoerce is actually safe, I promise, because all private requests have the same type, `a` and all the responses should also have type `a`.

instance (Reflex t, PerformEvent t m, MonadIO (Performable m), MonadIO m) => HasSendMessage t priv (PopupT t priv m) where
  sendMessage (msg :: Event t (priv a)) = do
    c <- PopupT $ lift ask
    sendMessage' c msg

instance (Reflex t, PerformEvent t m, MonadIO (Performable m), MonadIO m) => HasPublicMessage t pub (PageT t pub m) where
  sendPublicMessage (msg :: Event t (pub a)) = do
    c <- PageT ask
    sendMessage' c msg

instance (Reflex t, Monad m) => RequestPopup t (BackgroundT t pub priv m) where
  requestPopup f = BackgroundT $ tellEvent $ First <$> f
  requestSizedPopup _ = requestPopup

instance Monad m => HasPopupId (PopupT t priv m) where
  askPopupId = PopupT ask

instance MonadJSM m => HasCreateWindow (PopupT t priv m) where
  createWindow (WindowSpec { _windowSpec_url = url }) = void $ liftJSM $ jsg ("window" :: String) ^. js1 ("open" :: String) url
