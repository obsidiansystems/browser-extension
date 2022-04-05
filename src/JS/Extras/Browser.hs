{-|
  Description:
    Bindings for browser-specific runtimes.
-}
{-# Language CPP #-}
{-# Language UndecidableInstances #-}
module JS.Extras.Browser where

import Data.Text (Text)
import Language.Javascript.JSaddle

-- | Determine whether the app is running on firefox or chrome.
getBrowser :: JSM (Maybe Browser)
getBrowser = do
  c <- jsg chrome
  b <- jsg browser
  chromeIsUndefined <- valIsUndefined c
  browserIsUndefined <- valIsUndefined b
  pure $ if
    | chromeIsUndefined && browserIsUndefined -> Nothing
    | browserIsUndefined -> Just $ Browser_Chrome c -- Chrome is defined in both browsers, so we check if firefox's object is defined
    | otherwise -> Just $ Browser_Firefox b
  where
    chrome, browser :: JSString
    chrome = "chrome"
    browser = "browser"

-- | Supported browser types
data Browser
  = Browser_Firefox JSVal
  | Browser_Chrome JSVal

-- | Get the underlying javascript reference to the browser
unBrowser :: Browser -> JSVal
unBrowser = \case
  Browser_Chrome c -> c
  Browser_Firefox f -> f

-- | The browser-specific prefix for extension URLs.
browserExtensionPrefix :: Browser -> Text
browserExtensionPrefix = \case
  Browser_Chrome _ -> "chrome-extension://"
  Browser_Firefox _ -> "moz-extension://"

-- | Class for things that need to know which browser they're running in
class HasBrowser m where
  askBrowser :: m Browser
