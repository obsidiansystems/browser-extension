{-|
  Description:
    Class and instances for the browser extension when run as an actual extension bundle.
-}
{-# Language CPP #-}
{-# Language UndecidableInstances #-}
{-# Language UndecidableSuperClasses #-}
module Web.Browser.Extension 
  ( BrowserT(..)
  , runBrowserT
  , Extension
  , Requests(..)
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
import Data.Some
import Data.Text (Text)
import qualified Data.Text as T
import JS.Extras.Browser
import JS.Extras.JSON
import JS.Extras.Log
import qualified JS.Extras.Object as Obj
import JS.Extras.Window
import Language.Javascript.JSaddle hiding (create)
import Reflex.Dom.Core hiding (tag)
import Reflex.Host.Class
import Web.Browser.Extension.Interface
import Web.Browser.Extension.Log
import Web.Browser.Extension.Message
import Web.Browser.Extension.Popup
import Web.Browser.Extension.Storage

-- * Extension-in-Browser

-- | The browser extension context
newtype BrowserT (pub :: * -> *) (priv :: * -> *) m a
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
    , Prerender js t
    , TriggerEvent t
    , HasDocument
    )

instance MonadTrans (BrowserT pub priv) where
  lift = BrowserT . lift . lift

instance Adjustable t m => Adjustable t (BrowserT pub priv m) where
  runWithReplace a e = BrowserT $ runWithReplace (unBrowserT a) (unBrowserT <$> e)
  traverseDMapWithKeyWithAdjust f m e = BrowserT $ traverseDMapWithKeyWithAdjust (\k v -> unBrowserT $ f k v) m e
  traverseIntMapWithKeyWithAdjust f m e = BrowserT $ traverseIntMapWithKeyWithAdjust (\k v -> unBrowserT $ f k v) m e
  traverseDMapWithKeyWithAdjustWithMove f m e = BrowserT $ traverseDMapWithKeyWithAdjustWithMove (\k v -> unBrowserT $ f k v) m e

instance PrimMonad m => PrimMonad (BrowserT pub priv m) where
  type PrimState (BrowserT pub priv m) = PrimState m
  primitive = lift . primitive

instance PerformEvent t m => PerformEvent t (BrowserT pub priv m) where
  type Performable (BrowserT pub priv m) = BrowserT pub priv (Performable m)
  performEvent e = BrowserT $ ReaderT $ \b -> FreshIdT $ ReaderT $ \idref ->
    performEvent $ ($ idref) . runReaderT . unFreshIdT . ($ b) . runReaderT . unBrowserT <$> e
  performEvent_ e = BrowserT $ ReaderT $ \b -> FreshIdT $ ReaderT $ \idref ->
    performEvent_ $ ($ idref) . runReaderT . unFreshIdT . ($ b) . runReaderT . unBrowserT <$> e

-- | Run a browser extension
runBrowserT
  :: MonadIO m
  => Browser
  -> BrowserT pub priv m a
  -> m a
runBrowserT b f = runFreshIdT $ runReaderT (unBrowserT f) b

instance Monad m => HasBrowser (BrowserT pub priv m) where
  askBrowser = BrowserT $ ask

instance MonadJSM m => HasStorage (BrowserT pub priv m) where
  set o = askBrowser >>= liftJSM . \case
    Browser_Firefox f -> void $ extSetImpl f o
    Browser_Chrome c -> void $ extSetImpl c o
  get k = askBrowser >>= liftJSM . \case
    Browser_Firefox f -> extGetImpl f k
    Browser_Chrome c -> extGetImpl c k

extSetImpl :: JSVal -> Object -> JSM JSVal
extSetImpl browser o = browser
  ^. js ("storage" :: JSString)
  ^. js ("local" :: JSString)
  ^. js2 ("set" :: JSString) o Obj.doNothing

extGetImpl :: JSVal -> JSString -> JSM (Maybe JSVal)
extGetImpl browser k = do
  v <- liftIO newEmptyMVar
  void $ browser
    ^. js ("storage" :: JSString)
    ^. js ("local" :: JSString)
    ^. js2
        ("get" :: JSString)
        [toJSString k]
        (fun $ \_ _ [result] -> liftIO $ putMVar v result)
  Obj.lookup (toJSString k) =<< makeObject =<< liftIO (takeMVar v)

instance MonadJSM m => HasCreateWindow (BrowserT pub priv m) where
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
  => HasSendMessage t private (BrowserT public private m) where
  sendMessage (msgE :: Event t (private a)) = do
    browser <- unBrowser <$> askBrowser
    performEvent $ ffor msgE $ \msg -> do
      req :: JSVal <- liftJSM $ jsValFromJSON $ Aeson.toJSON $ (Requests_Internal msg :: Requests public private a)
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
        Just v -> resultToEither $
          has @(Aeson.FromJSON) msg $ Aeson.fromJSON v

resultToEither :: Aeson.Result a -> Either Text a
resultToEither = \case
  Aeson.Success a -> Right a
  Aeson.Error e -> Left (T.pack e)

runtime :: JSString
runtime = "runtime"

instance (Extension pub priv, MonadJSM m) => HasOnMessage pub priv (BrowserT pub priv m) where
  onMessage f = do
    b <- askBrowser
    void $ liftJSM $ unBrowser b
      ^. js runtime
      ^. js ("onMessage"::JSString)
      ^. js1 ("addListener"::JSString) (fun $ \_ _ [request, sender, sendResponse] -> do -- TODO sender
          req <- requestFromJSVal request
          case req of
            Right (Some v) -> do
              response <- f v
              responseJS <- jsValFromJSON $ has @(Aeson.ToJSON) v $ Aeson.toJSON response
              void $ call sendResponse sendResponse responseJS
            Left e -> error $ T.unpack e -- TODO
          )

requestFromJSVal
  :: (Extension pub priv)
  => JSVal
  -> JSM (Either Text (Some (Requests pub priv)))
requestFromJSVal j = jsValToJSON j >>= \case
  Nothing -> pure $ Left "requestFromJSVal: Unable to read value as JSON"
  Just v -> pure $ resultToEither $ Aeson.fromJSON v

instance (MonadJSM (Performable m), PerformEvent t m)
  => HasLog t (BrowserT pub priv m) where
  log = performEvent_ . fmap (liftJSM . consoleLog . displayWithLevel)

instance (PerformEvent t m, Reflex t, MonadJSM (Performable m)) => RequestPopup t (BrowserT pub priv m) where
  requestPopup e = performEvent_ $ ffor e $ \popupId -> do
    let spec = WindowSpec
          { _windowSpec_height = 500
          , _windowSpec_width = 250
          , _windowSpec_url = case popupId of
              Nothing -> "popup.html"
              Just pid -> "popup.html?popupId=" <> freshIdToJSString pid
          , _windowSpec_name = ""
          , _windowSpec_type = WindowType_Popup
          }
    createWindow spec

instance MonadJSM m => HasPopupId (BrowserT pub priv m) where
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
      Just v -> fmap (join . fmap freshIdFromJSString) $ (fromJSVal v :: JSM (Maybe JSString))
