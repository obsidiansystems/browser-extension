{-# Language FlexibleContexts #-}
{-# Language LambdaCase #-}
{-# Language MultiWayIf #-}
{-# Language OverloadedStrings #-}
module Web.Browser.Extension.Background where

import Data.List
import Control.Lens ((^.))
import Control.Monad
import Control.Monad.IO.Class
import GHCJS.Foreign
import JS.Extras.Log
import qualified JS.Extras.Object as Obj
import Language.Javascript.JSaddle hiding (create)
import Reflex.Dom.Core
import Web.Browser.Extension.Message

background :: (DomBuilder t m, MonadIO m) => m ()
background = do
  liftIO $ onMessage $ \v -> do
    consoleLog (_incoming_message v)
    action <- mapM valToStr =<< Obj.lookup "action" =<< makeObject (_incoming_message v)
    let popupSpec = WindowSpec
          { _windowSpec_height = 400
          , _windowSpec_width = 300
          , _windowSpec_status = False
          , _windowSpec_scrollbars = True
          , _windowSpec_resizable = False
          , _windowSpec_path = "/popup.jsexe/index.html"
          , _windowSpec_name = "Popup"
          }
    detectBrowser >>= \case
      Nothing -> pure ()
      Just Browser_Chrome -> 
        if action == Just "launch"
          then createWindowChrome popupSpec
          else pure ()
      Just Browser_Firefox ->
        if action == Just "launch"
          then createWindowFirefox popupSpec
          else pure ()
    pure jsNull
  where

data WindowSpec = WindowSpec
  { _windowSpec_height :: Int
  , _windowSpec_width :: Int
  , _windowSpec_status :: Bool
  , _windowSpec_scrollbars :: Bool
  , _windowSpec_resizable :: Bool
  , _windowSpec_path :: JSString
  , _windowSpec_name :: JSString
  }

createWindowChrome :: WindowSpec -> IO ()
createWindowChrome spec = do
  void $ jsg window ^. js3
    open
    (_windowSpec_path spec)
    (_windowSpec_name spec)
    windowParams
  where
    open, window, windowParams :: JSString
    open = "open"
    window = "window"
    windowParams = toJSString $ intercalate ","
      [ "width=" <> show (_windowSpec_width spec)
      , "height=" <> show (_windowSpec_height spec)
      , "status=" <> yesno (_windowSpec_status spec)
      , "scrollbars=" <> yesno (_windowSpec_scrollbars spec)
      , "resizable=" <> yesno (_windowSpec_resizable spec)
      ]
    yesno a = if a then "yes" else "no"

createWindowFirefox :: WindowSpec -> IO ()
createWindowFirefox spec = do
  windowObj <- do
    h <- toJSVal $ _windowSpec_height spec
    w <- toJSVal $ _windowSpec_width spec
    url <- toJSVal $ _windowSpec_path spec
    Obj.toObject
      [ ("height" :: JSString, h)
      , ("width", w)
      , ("url", url)
      ]
  void $ jsg browser ^. js windows ^. js1 create windowObj
  where
    browser, windows, create :: JSString
    browser = "browser"
    windows = "windows"
    create = "create"

data Browser = Browser_Chrome | Browser_Firefox

detectBrowser :: IO (Maybe Browser)
detectBrowser = do
  c <- jsg chrome
  b <- jsg browser
  chromeIsUndefined <- valIsUndefined c
  browserIsUndefined <- valIsUndefined b
  pure $ if
    | chromeIsUndefined && browserIsUndefined -> Nothing
    | browserIsUndefined -> Just Browser_Chrome -- Chrome is defined in both browsers, so we check if firefox's object is defined
    | otherwise -> Just Browser_Firefox
  where
    chrome, browser :: JSString
    chrome = "chrome"
    browser = "browser"
