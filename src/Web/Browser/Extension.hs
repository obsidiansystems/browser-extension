{-|
  Description:
    Class and instances for the browser extension when run as an actual extension bundle.
-}
{-# Language CPP #-}
{-# Language InstanceSigs #-}
{-# Language TupleSections #-}
{-# Language UndecidableInstances #-}
{-# Language UndecidableSuperClasses #-}
#ifdef ghcjs_HOST_OS
{-# LANGUAGE JavaScriptFFI, InterruptibleFFI #-}
#endif
module Web.Browser.Extension
  ( BrowserT(..)
  , runBrowserT
  , Extension
  , Requests(..)
  , runtimeExtensionId
  ) where

import Control.Concurrent.MVar
import Control.Lens ((^.))
import Control.Monad
import Control.Monad.Fix
import Control.Monad.FreshId
import Control.Monad.IO.Class
import Control.Monad.Primitive
import Control.Monad.Ref
import Control.Monad.Trans
import Control.Monad.Trans.Reader
import qualified Data.Aeson as Aeson
import Data.Constraint.Extras
import Data.Dependent.Sum
import Data.Functor.Identity
import Data.GADT.Compare
import Data.Some
import Data.Text (Text)
import qualified Data.Text as T
#ifdef ghcjs_HOST_OS
import qualified "ghcjs-base" GHCJS.Foreign as GHCJS
import qualified "ghcjs-prim" GHCJS.Prim as GHCJS
import qualified "ghcjs-base" GHCJS.Marshal as GHCJS
#else
import qualified "ghcjs-base-stub" GHCJS.Foreign as GHCJS
import qualified "ghcjs-base-stub" GHCJS.Prim as GHCJS
import qualified "ghcjs-base-stub" GHCJS.Marshal as GHCJS
#endif
import GHCJS.Foreign.Callback
import JS.Extras.Browser
import JS.Extras.JSON
import JS.Extras.Log
import qualified JS.Extras.Object as Obj
import JS.Extras.Window
import Language.Javascript.JSaddle hiding (create)
import Reflex.Dom.Core hiding (tag)
import Reflex.Host.Class
import Web.Browser.Extension.Interface
import qualified Web.Browser.Extension.Log as Log
import Web.Browser.Extension.Message
import Web.Browser.Extension.Popup
import Web.Browser.Extension.Storage
import Web.Browser.Extension.Install

-- * Extension-in-Browser

-- | The browser extension context
newtype BrowserT t (pub :: * -> *) (priv :: * -> *) m a
  = BrowserT { unBrowserT :: ReaderT Browser (FreshIdT m) a }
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

instance MonadTrans (BrowserT t pub priv) where
  lift = BrowserT . lift . lift

instance Adjustable t m => Adjustable t (BrowserT t pub priv m) where
  runWithReplace a e = BrowserT $ runWithReplace (unBrowserT a) (unBrowserT <$> e)
  traverseDMapWithKeyWithAdjust f m e = BrowserT $ traverseDMapWithKeyWithAdjust (\k v -> unBrowserT $ f k v) m e
  traverseIntMapWithKeyWithAdjust f m e = BrowserT $ traverseIntMapWithKeyWithAdjust (\k v -> unBrowserT $ f k v) m e
  traverseDMapWithKeyWithAdjustWithMove f m e = BrowserT $ traverseDMapWithKeyWithAdjustWithMove (\k v -> unBrowserT $ f k v) m e

instance PrimMonad m => PrimMonad (BrowserT t pub priv m) where
  type PrimState (BrowserT t pub priv m) = PrimState m
  primitive = lift . primitive

instance PerformEvent t m => PerformEvent t (BrowserT t pub priv m) where
  type Performable (BrowserT t pub priv m) = BrowserT t pub priv (Performable m)
  performEvent e = BrowserT $ ReaderT $ \b -> FreshIdT $ ReaderT $ \idref ->
    performEvent $ flip runReaderT idref . unFreshIdT . flip runReaderT b . unBrowserT <$> e
  performEvent_ e = BrowserT $ ReaderT $ \b -> FreshIdT $ ReaderT $ \idref ->
    performEvent_ $ flip runReaderT idref . unFreshIdT . flip runReaderT b . unBrowserT <$> e

instance MonadIO m => MonadFreshId (BrowserT t pub priv m) where
  getNextFreshId = BrowserT $ lift getNextFreshId

-- | Run a browser extension
runBrowserT
  :: MonadIO m
  => Browser
  -> BrowserT t pub priv m a
  -> m a
runBrowserT b f = runFreshIdT $ runReaderT (unBrowserT f) b

instance Monad m => HasBrowser (BrowserT t pub priv m) where
  askBrowser = BrowserT ask

instance MonadJSM m => HasStorage (BrowserT t pub priv m) where
  set o = liftJSM . extSetImplByBrowser o =<< askBrowser
  get k = liftJSM . extGetImplByBrowser k =<< askBrowser
  clear = liftJSM . extClearImplByBrowser =<< askBrowser

instance MonadJSM m => HasExplicitStorage (BrowserT t pub priv m) where
  askStorage = do
    b <- askBrowser
    pure $ Storage (`extSetImplByBrowser` b) (`extGetImplByBrowser` b) (extClearImplByBrowser b)

extSetImplByBrowser :: Object -> Browser -> JSM ()
extSetImplByBrowser o = \case
  Browser_Firefox f -> void $ extSetImpl f o
  Browser_Chrome c -> void $ extSetImpl c o

-- Rather than using the object underlying the browser, we use a pair of
-- foreign imports to trick GHCJS into preserving the string
-- "chrome.local.storage" in the compiled extension.
extGetImplByBrowser :: JSString -> Browser -> JSM (Maybe JSVal)
extGetImplByBrowser k = \case
  Browser_Firefox f -> extGetImplGeneric f k
  Browser_Chrome c -> extGetImplChrome c k

extClearImplByBrowser :: Browser -> JSM ()
extClearImplByBrowser = \case
  Browser_Firefox f -> extClearImpl f
  Browser_Chrome c -> extClearImpl c

extSetImpl :: JSVal -> Object -> JSM JSVal
extSetImpl browser o = browser
  ^. js ("storage" :: JSString)
  ^. js ("local" :: JSString)
  ^. js2 ("set" :: JSString) o Obj.doNothing

extGetImplGeneric :: JSVal -> JSString -> JSM (Maybe JSVal)
extGetImplChrome :: JSVal -> JSString -> JSM (Maybe JSVal)
#ifdef ghcjs_HOST_OS

-- This is quite ugly but we need to preserve *both* the strings
-- browser.storage.local.get and chrome.storage.local.get in the
-- generated code, to convince automated extension marketplace screening
-- that we actually use the storage permission.

foreign import javascript unsafe
  "browser.storage.local.get($1, $2)"
  extGetImplGeneric_ :: JSString -> Callback (JSVal -> IO a) -> IO ()
extGetImplGeneric _ key = liftIO $ do
  out <- newEmptyMVar
  readCb <- liftIO $ asyncCallback1 (putMVar out)
  extGetImplGeneric_ key readCb
  Obj.lookup key =<< makeObject =<< liftIO (takeMVar out)

foreign import javascript unsafe
  "chrome.storage.local.get($1, $2)"
  extGetImplChrome_ :: JSString -> Callback (JSVal -> IO a) -> IO ()
extGetImplChrome _ key = liftIO $ do
  out <- newEmptyMVar
  readCb <- liftIO $ asyncCallback1 (putMVar out)
  extGetImplChrome_ key readCb
  Obj.lookup key =<< makeObject =<< liftIO (takeMVar out)

#else
-- Fall back to JSaddle-based impl outside GHCJS host env.:
extGetImplChrome = extGetImplFallback_
extGetImplGeneric = extGetImplFallback_
extGetImplFallback_ :: JSVal -> JSString -> JSM (Maybe JSVal)
extGetImplFallback_ browser k = do
  v <- liftIO newEmptyMVar
  void $ browser
    ^. js ("storage" :: JSString)
    ^. js ("local" :: JSString)
    ^. js2
        ("get" :: JSString)
        [toJSString k]
        (fun $ \_ _ [result] -> liftIO $ putMVar v result)
  Obj.lookup (toJSString k) =<< makeObject =<< liftIO (takeMVar v)
#endif

extClearImpl :: JSVal -> JSM ()
extClearImpl browser = void $ browser
  ^. js ("storage" :: JSString)
  ^. js ("local" :: JSString)
  ^. js1 ("clear" :: JSString) Obj.doNothing

instance MonadJSM m => HasCreateWindow (BrowserT t pub priv m) where
  createWindow spec = askBrowser >>= \b -> liftJSM $ do
    let windows, create :: JSString
        windows = "windows"
        create = "create"
    windowObj <- do
      h <- toJSVal $ _windowSpec_height spec
      w <- toJSVal $ _windowSpec_width spec
      url <- toJSVal $ _windowSpec_url spec
      winType <- toJSVal $ windowType $ _windowSpec_type spec
      Obj.toObject
        [ ("height" :: JSString, h)
        , ("width", w)
        , ("url", url)
        , ("type", winType)
        ]
    void $ unBrowser b ^. js windows ^. js1 create windowObj

instance (Extension public private, MonadJSM (Performable m), Reflex t, PerformEvent t m)
  => HasSendMessage t private (BrowserT t public private m) where
  sendMessage (msgE :: Event t (private a)) = do
    browser <- unBrowser <$> askBrowser
    performEvent $ ffor msgE $ \msg -> do
      req :: JSVal <- liftJSM $ jsValFromJSON $ Aeson.toJSON msg
      var <- liftIO newEmptyMVar
      _ <- liftJSM
        $ browser
        ^. js runtime
        ^. js2
            ("sendMessage"::JSString)
            req
            (fun $ \_ _ [rsp] -> liftIO $ putMVar var rsp)
      jsonReply <- liftJSM . jsValToJSON =<< liftIO (takeMVar var)
      pure $ case jsonReply of
        Nothing -> Left "Unable to read value as JSON"
        Just v -> resultToEither $ has @(Aeson.FromJSON) msg $ Aeson.fromJSON v

resultToEither :: Aeson.Result a -> Either Text a
resultToEither = \case
  Aeson.Success a -> Right a
  Aeson.Error e -> Left (T.pack e)

runtime :: JSString
runtime = "runtime"

addOnMessageListener :: Browser -> Callback (GHCJS.JSVal -> GHCJS.JSVal -> GHCJS.JSVal -> IO GHCJS.JSVal) -> IO ()
#ifdef ghcjs_HOST_OS
foreign import javascript unsafe
  "$1['runtime']['onMessage']['addListener']($2)"
  addOnMessageListener_ :: JSVal -> Callback (GHCJS.JSVal -> GHCJS.JSVal -> GHCJS.JSVal -> IO GHCJS.JSVal) -> IO ()
addOnMessageListener b c = addOnMessageListener_ (unBrowser b) c
#else
addOnMessageListener _ _ = error "addOnMessageListener: Not supported on this platform"
#endif

sendResponse :: GHCJS.JSVal -> GHCJS.JSVal -> JSM ()
#ifdef ghcjs_HOST_OS
foreign import javascript unsafe
  "(function() { $1($2); })()"
  sendResponse_ :: GHCJS.JSVal -> GHCJS.JSVal -> IO ()
sendResponse = sendResponse_
#else
sendResponse _ _ = error "sendResponse: Not supported on this platform"
#endif

ghcjsJSValToJSaddleJSVal :: GHCJS.JSVal -> JSM JSVal
#ifdef ghcjs_HOST_OS
foreign import javascript unsafe
  "(function() { return $1; })()"
  convertJsVal_ :: GHCJS.JSVal -> IO JSVal
ghcjsJSValToJSaddleJSVal = convertJsVal_
#else
ghcjsJSValToJSaddleJSVal _ = error "ghcjsJSValToJSaddleJSVal: Not supported on this platform"
#endif

-- | Fetch the extension identifier text from the given 'Browser'\'s
-- runtime namespace. When running in the simulator, this always returns
-- 'Nothing'. On an actual browser, this will always return 'Just' the
-- extension's identifier.
runtimeExtensionId :: Browser -> JSM (Maybe Text)
#ifdef ghcjs_HOST_OS
foreign import javascript unsafe
  "$1['runtime']['id']"
  runtimeExtensionId_ :: JSVal -> IO JSVal
runtimeExtensionId b = GHCJS.fromJSVal =<< runtimeExtensionId_ (unBrowser b)
#else
runtimeExtensionId _ = pure Nothing
#endif

addOnInstalledListener :: Browser -> Callback (GHCJS.JSVal -> IO ()) -> IO ()
#ifdef ghcjs_HOST_OS
foreign import javascript unsafe
  "$1['runtime']['onInstalled']['addListener']($2)"
  addOnInstalledListener_ :: JSVal -> Callback (GHCJS.JSVal -> IO ()) -> IO ()
addOnInstalledListener b c = addOnInstalledListener_ (unBrowser b) c
#else
addOnInstalledListener _ _ = error "addOnInstalledListener: Not supported on this platform"
#endif

-- | Disambiguates whether the message arrived via 'onPrivateMessage' or 'onPublicMessage'.
data BrowserMsgVis
  = BrowserMsgVis_Public  -- ^ This is the browser-side *public* message handler
  | BrowserMsgVis_Private -- ^ This is the browser-side *private* message handler
  deriving (Eq, Show)

instance
  ( Extension pub priv
  , MonadJSM m
  , TriggerEvent t m
  , PerformEvent t m
  , MonadJSM (Performable m)
  , MonadHold t m
  , MonadFix m
  , GCompare priv
  ) => HasPrivateHandler t priv (BrowserT t pub priv m) where
  onPrivateMessage = onMessage BrowserMsgVis_Private

instance
  ( Extension pub priv
  , MonadJSM m
  , TriggerEvent t m
  , PerformEvent t m
  , MonadJSM (Performable m)
  , MonadHold t m
  , MonadFix m
  , GCompare pub
  ) => HasPublicHandler t pub (BrowserT t pub priv m) where
  onPublicMessage = onMessage BrowserMsgVis_Public

-- | Handle messages from the browser, possibly discarding messages
-- depending on their visibility.
onMessage
  :: ( TriggerEvent t m
     , MonadIO m
     , HasBrowser m
     , PerformEvent t m
     , Has Aeson.ToJSON req
     , Aeson.FromJSON (Some req)
     , Log.HasLog t m
     , MonadHold t m
     , MonadFix m
     , GCompare req
     , MonadJSM (Performable m)
     )
  => BrowserMsgVis
  -- ^ Whether this is the public or private message handler. The public
  -- message handler drops all private messages.
  -> (forall p. Traversable p => Event t (p (Message req)) -> m (Event t (p (DSum req Identity))))
  -- ^ The callback for handling this kind of message
  -> m ()
onMessage t f = do
  (e, trigger) <- newTriggerEvent
  b <- askBrowser

  onMessageHandler <- liftIO . syncCallback3' $ \message sender rspFn -> do
    liftIO (trigger (message, sender, rspFn))
    pure GHCJS.jsTrue

  liftIO $ addOnMessageListener b onMessageHandler

  decoded <- performEvent $ ffor e $ \(msg, sender, rspFn) -> do
    v :: Maybe Aeson.Value <- liftIO $ GHCJS.fromJSVal msg

    extid <- liftJSM $ runtimeExtensionId b
    sender' <- liftJSM $ newMessageSender <$> ghcjsJSValToJSaddleJSVal sender

    let
      handle =
        case v of
          Nothing -> Left "Message was not JSON"
          Just v' -> fmap ((rspFn,) . (Message sender')) $ resultToEither $ Aeson.fromJSON v'

    case t of
    -- If this is the private message handler, then we must discard any
    -- message whose sender URL doesn't match an extension URL, and our
    -- extension URL at that.
      BrowserMsgVis_Private -> do
        allowed <- privMsgAllowed b sender' extid
        pure $
          if allowed
            then handle
            else Left "This MessageSender is not allowed to send private requests"

      BrowserMsgVis_Public -> pure handle

  let (err, req) = fanEither decoded
  Log.debug $ (("onMessage: " <> T.pack (show t) <> ": ")<>) <$> err
  rsp <- f req

  performEvent_ $ ffor rsp $ \(send, k :=> Identity response) -> do
    rspJson <- liftIO $ GHCJS.toJSVal $ has @Aeson.ToJSON k $ Aeson.toJSON response
    liftJSM $ sendResponse send rspJson

-- | Determine whether the given 'MessageSender' is allowed to send
-- private messages to the extension. For this to be the case, the
-- sender URL must match the browser-specific URL prefix, and the
-- extension ID must be the same. If there is no extension ID, then it
-- is assumed we are running in the simulator, and private messages are
-- allowed.
privMsgAllowed
  :: MonadJSM m
  => Browser
  -> MessageSender
  -> Maybe Text -- ^ The extension ID fetched from the browser
  -> m Bool
privMsgAllowed browser sender = \case
  Nothing -> pure True -- if there is no extension identifier, assume this is the simulator and allow everything
  Just extId -> do
    url <- fmap textFromJSString <$> getSenderUrl sender
    pure $ case url of
      Just urlText ->
        browserExtensionPrefix browser `T.isPrefixOf` urlText && -- make sure url is browser-extension://<id>
        extId `T.isPrefixOf` (T.drop (T.length (browserExtensionPrefix browser)) urlText) -- make sure <id> is our id
      _ -> False

instance (MonadJSM (Performable m), PerformEvent t m)
  => Log.HasLog t (BrowserT t pub priv m) where
  log = performEvent_ . fmap (liftJSM . consoleLog . Log.displayWithLevel)

instance (PerformEvent t m, Reflex t, MonadJSM (Performable m)) => RequestPopup t (BrowserT t pub priv m) where
  requestPopup = requestSizedPopup (Nothing, Nothing)
  requestSizedPopup (w,h) e = performEvent_ $ ffor e $ \popupId -> do
    let spec = WindowSpec
          { _windowSpec_height = h
          , _windowSpec_width = w
          , _windowSpec_url = case popupId of
              Nothing -> "/popup.jsexe/index.html"
              Just pid -> "/popup.jsexe/index.html?popupId=" <> freshIdToJSString (unPopupId pid)
          , _windowSpec_name = ""
          , _windowSpec_type = WindowType_Popup
          }
    createWindow spec

instance MonadJSM m => HasPopupId (BrowserT t pub priv m) where
  askPopupId = liftJSM $ do
    loc <- jsg ("document" :: JSString)
      ^. js ("location" :: JSString)
      ^. js ("search" :: JSString)
      ^. js1 ("substring" :: JSString) (1 :: Int)
    urlSearchParams <- new (jsg ("URLSearchParams" :: JSString)) loc
    result <- urlSearchParams ^. js1 ("get" :: JSString) ("popupId" :: JSString)
    mval <- Obj.toMaybe result
    case mval of
      Nothing -> pure Nothing
      Just v -> fmap (fmap PopupId . join . fmap freshIdFromJSString) $
        (fromJSVal v :: JSM (Maybe JSString))

instance (MonadJSM m, Reflex t, TriggerEvent t m) => OnInstalled t (BrowserT t pub priv m) where
  getOnInstalled = do
    (event, trigger) <- newTriggerEvent
    browser <- askBrowser

    liftJSM $ do
      jsm <- askJSM
      let
        fetchkey :: FromJSVal a => GHCJS.JSVal -> JSString -> IO (Maybe a)
        fetchkey object key = flip runJSM jsm $ do
          obj' <- ghcjsJSValToJSaddleJSVal object
          fromJSVal =<< obj' ^. js (key :: JSString)

      callback <- liftIO $ syncCallback1 ContinueAsync $ \deets -> do
        reason <- fetchkey deets "reason"
        case (reason :: Maybe String) of
          -- NB: Firefox throws "browser_update" and Chrome throws
          -- "chrome_update". Typical. Fortunately the other browsers
          -- either don't support it or use one of those two:
          -- https://developer.mozilla.org/en-US/docs/Mozilla/Add-ons/WebExtensions/API/runtime/OnInstalledReason
          Just "browser_update" -> trigger InstallEvent_BrowserUpdate
          Just "chrome_update" -> trigger InstallEvent_BrowserUpdate

          Just "update" -> do
            prev <- fetchkey deets ("previousVersion" :: JSString)
            foldMap (trigger . InstallEvent_Update) prev

          Just "install" -> liftIO $ trigger InstallEvent_Install
          _ -> pure ()
          -- Technically both "Nothing" and "Just _" are impossible at
          -- this point but browsers are fickle beasts; Rather than
          -- exploding, we just don't trigger the event.

      liftIO $ addOnInstalledListener browser callback

    pure event
