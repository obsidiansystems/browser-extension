{-# Language FlexibleContexts #-}
{-# Language LambdaCase #-}
{-# Language OverloadedStrings #-}
module Web.Browser.Extension.Background where

import Control.Lens ((^.))
import Control.Monad
import Control.Monad.IO.Class
import GHCJS.Foreign
import JS.Extras.Log
import qualified JS.Extras.Object as Obj
import Language.Javascript.JSaddle hiding (create)
import JS.Extras.Browser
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
          , _windowSpec_path = "/popup.jsexe/index.html"
          , _windowSpec_name = "Popup"
          }
    if action == Just "launch"
      then withBrowser_ $ createWindow popupSpec
      else pure ()
    pure jsNull

data WindowSpec = WindowSpec
  { _windowSpec_height :: Int
  , _windowSpec_width :: Int
  , _windowSpec_path :: JSString
  , _windowSpec_name :: JSString
  }

createWindow :: WindowSpec -> JSVal -> IO ()
createWindow spec browser = do
  windowObj <- do
    h <- toJSVal $ _windowSpec_height spec
    w <- toJSVal $ _windowSpec_width spec
    url <- toJSVal $ _windowSpec_path spec
    winType <- toJSVal ("popup" :: JSString)
    Obj.toObject
      [ ("height" :: JSString, h)
      , ("width", w)
      , ("url", url)
      , ("type", winType)
      ]
  void $ browser ^. js windows ^. js1 create windowObj
  where
    windows, create :: JSString
    windows = "windows"
    create = "create"
