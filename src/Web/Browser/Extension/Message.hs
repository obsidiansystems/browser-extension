{-|
  Description:
    Bindings to the extension message passing api. See the documentation
    <https://developer.chrome.com/docs/extensions/mv2/messaging/ here>.
-}
{-# Language CPP #-}
{-# Language UndecidableInstances #-}

module Web.Browser.Extension.Message
  ( onMessage
  , HasOnMessage
  , HasSendMessage(..)
  , postMessage
  , mkMessage
  , onWindowMessage
  ) where

import Control.Concurrent.MVar
import Control.Lens ((^.))
import Control.Monad
import Control.Monad.IO.Class
import Control.Monad.Trans.Reader
import qualified Data.Aeson as Aeson
import Data.Constraint.Extras
import Data.Some
import qualified Data.Text as T
import Data.Text (Text)
import GHCJS.DOM
import GHCJS.DOM.EventM
import GHCJS.DOM.WindowEventHandlers
import JS.Extras.Browser
import JS.Extras.JSON
import JS.Extras.Log
import JS.Extras.Object
import Language.Javascript.JSaddle
import Reflex
import Web.Browser.Extension

class HasSendMessage t private m | m -> private where
  -- | Send a message to a listening extension. Can be invoked from a content script or a popup.
  sendMessage :: Event t (private a) -> m (Event t (Either Text a))

instance (Extension public private, MonadJSM (Performable m), Reflex t, PerformEvent t m)
  => HasSendMessage t private (BrowserT public private m) where
  sendMessage (msgE :: Event t (private a)) = performEvent $ ffor msgE $ \msg -> do
    req :: JSVal <- liftJSM $ jsValFromJSON $ Aeson.toJSON $ (Requests_Internal msg :: Requests public private a)
    browser <- unBrowser <$> askBrowser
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
  Aeson.Error err -> Left (T.pack err)

runtime :: JSString
runtime = "runtime"

class HasOnMessage public private m | m -> public private where
  -- | Install the onMessage listener. This should be used in the background page
  -- to handle messages sent by the content and popup pages.
  onMessage :: (forall a. Requests public private a -> JSM a) -> m ()

requestFromJSVal
  :: (Extension pub priv)
  => JSVal
  -> JSM (Either Text (Some (Requests pub priv)))
requestFromJSVal j = jsValToJSON j >>= \case
  Nothing -> pure $ Left "requestFromJSVal: Unable to read value as JSON"
  Just v -> pure $ resultToEither $ Aeson.fromJSON v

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
            Left err -> error $ T.unpack err -- TODO
          )

-- | Post a message from a webpage to the content script
postMessage :: ToJSString a => Object -> a -> JSM JSVal
postMessage msgs targetOrigin =
  jsg ("window" :: JSString) ^. js2 ("postMessage" :: JSString) msgs targetOrigin

-- | Handle messages content messages
onWindowMessage :: JSM ()
onWindowMessage = do
  win <- currentWindowUnchecked
  void $ win `on` message $ do
    e <- ask
    e' <- liftJSM $ makeObject =<< toJSVal e
    src <- liftJSM $ getProp "source" e'
    srcIsWindow <- liftJSM $ strictEqual src win
    liftJSM $ if srcIsWindow
      then consoleLog ("received window message" :: JSString)
      else consoleLog ("received non-window message" :: JSString)

mkMessage :: Text -> Text -> JSM Object
mkMessage k v = singleton k v
