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
{-# Language ScopedTypeVariables #-}
{-# Language TypeApplications #-}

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

class HasSendMessage m where
  -- | Send a message to a listening extension. Can be invoked from a content script or a popup.
  sendMessage :: JSVal -> m JSVal

instance MonadJSM m => HasSendMessage (BrowserT ext m) where
  sendMessage msgs = askBrowser >>= \case
    Browser_Chrome b -> extSendMessage b msgs
    Browser_Firefox b -> extSendMessage b msgs

extSendMessage :: MonadJSM m => JSVal -> JSVal -> m JSVal
extSendMessage browser msg = do
  var <- liftIO newEmptyMVar
  liftJSM
    $ browser
    ^. js runtime
    ^. js2
        ("sendMessage"::JSString)
        msg
        (fun $ \_ _ [rsp] -> liftIO $ putMVar var rsp)
  liftIO (takeMVar var)

resultToEither :: Aeson.Result a -> Either Text a
resultToEither = \case
  Aeson.Success a -> Right a
  Aeson.Error err -> Left (T.pack err)

runtime :: JSString
runtime = "runtime"

class HasOnMessage ext m | m -> ext where
  -- | Install the onMessage listener. This should be used in the background page
  -- to handle messages sent by the content and popup pages.
  onMessage :: (forall a. ExtensionRequests ext a -> JSM a) -> m ()

requestFromJSVal :: (Extension ext) => JSVal -> JSM (Aeson.Result (Some (ExtensionRequests ext)))
requestFromJSVal = fmap Aeson.fromJSON . valueToJSONValue

instance (Extension ext, MonadJSM m) => HasOnMessage ext (BrowserT ext m) where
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
