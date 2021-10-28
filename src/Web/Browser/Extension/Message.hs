{-|
  Description:
    Bindings to the extension message passing api. See the documentation
    <https://developer.chrome.com/docs/extensions/mv2/messaging/ here>.
-}
{-# Language CPP #-}
{-# Language FunctionalDependencies #-}
{-# Language JavaScriptFFI #-}
{-# Language LambdaCase #-}
{-# Language OverloadedStrings #-}
{-# Language PolyKinds #-}
{-# Language QuantifiedConstraints #-}
{-# Language ScopedTypeVariables #-}
{-# Language TypeApplications #-}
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
import Data.Aeson (Value)
import qualified Data.Aeson as Aeson
import Data.Constraint.Extras
import Data.Constraint.Forall
import Data.Proxy
import Data.Some
import qualified Data.Text as T
import Data.Text (Text)
import GHCJS.DOM
import GHCJS.DOM.EventM
import GHCJS.DOM.WindowEventHandlers
import JS.Extras.Browser
import JS.Extras.Log
import JS.Extras.Object
import Language.Javascript.JSaddle
import Language.Javascript.JSaddle.Native.Internal (jsonValueToValue, valueToJSONValue)
import Web.Browser.Extension
import Reflex

class HasSendMessage t private m | m -> private where
  -- | Send a message to a listening extension. Can be invoked from a content script or a popup.
  sendMessage :: Event t (private a) -> m (Event t (Either Text a))

instance (Extension public private, MonadJSM (Performable m), Reflex t, PerformEvent t m)
  => HasSendMessage t private (BrowserT public private m) where
  sendMessage (msgE :: Event t (private a)) = performEvent $ ffor msgE $ \msg -> do
    req :: JSVal <- liftJSM $ jsonValueToValue $ Aeson.toJSON $ (ExtensionRequests_Internal msg :: ExtensionRequests public private a)
    browser <- unBrowser <$> askBrowser
    var <- liftIO newEmptyMVar
    liftJSM
      $ browser
      ^. js runtime
      ^. js2
          ("sendMessage"::JSString)
          req
          (fun $ \_ _ [rsp] -> liftIO $ putMVar var rsp)
    jsonReply <- liftJSM . valueToJSONValue =<< liftIO (takeMVar var)
    pure $ resultToEither $ has @(Aeson.FromJSON) msg $ Aeson.fromJSON jsonReply

resultToEither :: Aeson.Result a -> Either Text a
resultToEither = \case
  Aeson.Success a -> Right a
  Aeson.Error err -> Left (T.pack err)

runtime :: JSString
runtime = "runtime"

class HasOnMessage public private m | m -> public private where
  -- | Install the onMessage listener. This should be used in the background page
  -- to handle messages sent by the content and popup pages.
  onMessage :: (forall a. ExtensionRequests public private a -> JSM a) -> m ()

requestFromJSVal :: (Extension pub priv) => JSVal -> JSM (Aeson.Result (Some (ExtensionRequests pub priv)))
requestFromJSVal = fmap Aeson.fromJSON . valueToJSONValue

instance (Extension pub priv, MonadJSM m) => HasOnMessage pub priv (BrowserT pub priv m) where
  onMessage f = do
    b <- askBrowser
    void $ liftJSM $ unBrowser b
      ^. js runtime
      ^. js ("onMessage"::JSString)
      ^. js1 ("addListener"::JSString) (fun $ \_ _ [request, sender, sendResponse] -> do -- TODO sender
          req <- requestFromJSVal request
          case req of
            Aeson.Success (Some v) -> do
              response <- f v
              responseJS <- jsonValueToValue $ has @(Aeson.ToJSON) v $ Aeson.toJSON response
              void $ call sendResponse sendResponse responseJS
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
