{-# Language MultiWayIf #-}
{-# Language OverloadedStrings #-}
{-# Language ScopedTypeVariables #-}
module JS.Extras.Browser where

import Control.Monad
import Language.Javascript.JSaddle

getBrowser :: JSM (Maybe JSVal)
getBrowser = do
  c <- jsg chrome
  b <- jsg browser
  chromeIsUndefined <- valIsUndefined c
  browserIsUndefined <- valIsUndefined b
  pure $ if
    | chromeIsUndefined && browserIsUndefined -> Nothing
    | browserIsUndefined -> Just c -- Chrome is defined in both browsers, so we check if firefox's object is defined
    | otherwise -> Just b
  where
    chrome, browser :: JSString
    chrome = "chrome"
    browser = "browser"

withBrowser
  :: (JSVal -> JSM a)
  -> JSM (Maybe a)
withBrowser f = do
  b <- getBrowser
  mapM f b

withBrowser_ :: (JSVal -> JSM a) -> JSM ()
withBrowser_ = void . withBrowser
