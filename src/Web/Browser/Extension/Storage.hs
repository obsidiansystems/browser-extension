{-|
  Description:
    Bindings to the extension storage api. See the documentation
    <https://developer.chrome.com/docs/extensions/reference/storage/ here>.
-}
{-# Language CPP #-}
{-# Language JavaScriptFFI #-}
module Web.Browser.Extension.Storage
  ( HasStorage(..)
  ) where

import Language.Javascript.JSaddle

-- | Get and set stored values
class HasStorage m where
  set :: Object -> m ()
  get :: JSString -> m (Maybe JSVal)
