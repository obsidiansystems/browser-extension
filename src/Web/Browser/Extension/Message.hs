{-# Language CPP #-}
{-# Language FlexibleContexts #-}
{-# Language JavaScriptFFI #-}
{-# Language OverloadedStrings #-}
{-# Language ScopedTypeVariables #-}

module Web.Browser.Extension.Message where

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

listen :: IO ()
listen = do
  void $ chromeRuntime ^. js ("onMessage"::JSString) ^. js1 ("addListener"::JSString) listener
  pure ()

sendMessage :: Object -> IO JSVal
sendMessage msgs = do
  var <- newEmptyMVar
  void $ chromeRuntime ^. js2 ("sendMessage"::JSString) msgs (fun $ \_ _ [response] -> liftIO $ putMVar var response)
  takeMVar var
