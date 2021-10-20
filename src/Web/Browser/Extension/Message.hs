{-|
  Description:
    Bindings to the extension message passing api.
    <https://developer.chrome.com/docs/extensions/reference/storage/ See the
    documentation here.>
-}
{-# Language CPP #-}
{-# Language JavaScriptFFI #-}
{-# Language OverloadedStrings #-}
{-# Language ScopedTypeVariables #-}

module Web.Browser.Extension.Message
  ( listen
  , sendMessage
  ) where

import Control.Concurrent.MVar
import Control.Lens
import Control.Monad
import Control.Monad.IO.Class
import Language.Javascript.JSaddle.Object
import Language.Javascript.JSaddle.Types

import JS.Extras.Log

chromeRuntime :: JSM JSVal
chromeRuntime = jsg ("chrome" :: JSString) ^. js ("runtime" :: JSString)

listener :: JSCallAsFunction
listener = fun $ \_ _ [request, _sender, sendResponse] -> do
  consoleLog request
  _ <- call sendResponse sendResponse request
  pure ()

-- | Install the onMessage listener. This should be used in the background page
-- to handle messages sent by the content and popup pages.
listen :: IO ()
listen =
  void $ chromeRuntime ^. js ("onMessage"::JSString) ^. js1 ("addListener"::JSString) listener

-- | Send a message to a listening extension
sendMessage :: Object -> IO JSVal
sendMessage msgs = do
  var <- newEmptyMVar
  void $ chromeRuntime ^. js2 ("sendMessage"::JSString) msgs (fun $ \_ _ [response] -> liftIO $ putMVar var response)
  takeMVar var
