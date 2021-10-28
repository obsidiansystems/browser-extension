{-# Language CPP #-}
{-# Language UndecidableInstances #-}
module JS.Extras.Browser where

import Control.Monad.Primitive
import Control.Monad.Trans.Reader
import Language.Javascript.JSaddle
import Reflex.Dom.Core
import Control.Monad.Fix
import Reflex.Host.Class
import Control.Monad.IO.Class
import Control.Monad.Ref
import Control.Monad.Trans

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

data Browser
  = Browser_Firefox JSVal
  | Browser_Chrome JSVal

newtype BrowserT ext m a = BrowserT { unBrowserT :: ReaderT Browser m a }
  deriving
    ( Functor
    , Applicative
    , DomBuilder t
    , Monad
    , MonadFix
    , MonadHold t
    , MonadIO
#ifndef ghcjs_HOST_OS
    , MonadJSM
#endif
    , MonadRef
    , MonadReflexCreateTrigger t
    , MonadSample t
    , MonadTrans
    , NotReady t
    -- , PerformEvent t
    , PostBuild t
    , Prerender js t
    , TriggerEvent t
    , HasDocument
    )

instance PerformEvent t m => PerformEvent t (BrowserT ext m) where
  type Performable (BrowserT ext m) = BrowserT ext (Performable m)
  performEvent e = BrowserT $ ReaderT $ \b ->
    performEvent $ ($ b) . runReaderT . unBrowserT <$> e
  performEvent_ e = BrowserT $ ReaderT $ \b ->
    performEvent_ $ ($ b) . runReaderT . unBrowserT <$> e

instance Adjustable t m => Adjustable t (BrowserT ext m) where
  runWithReplace a e = BrowserT $ runWithReplace (unBrowserT a) (unBrowserT <$> e)
  traverseDMapWithKeyWithAdjust f m e = BrowserT $ traverseDMapWithKeyWithAdjust (\k v -> unBrowserT $ f k v) m e
  traverseIntMapWithKeyWithAdjust f m e = BrowserT $ traverseIntMapWithKeyWithAdjust (\k v -> unBrowserT $ f k v) m e
  traverseDMapWithKeyWithAdjustWithMove f m e = BrowserT $ traverseDMapWithKeyWithAdjustWithMove (\k v -> unBrowserT $ f k v) m e

instance PrimMonad m => PrimMonad (BrowserT ext m) where
  type PrimState (BrowserT ext m) = PrimState m
  primitive = lift . primitive

runBrowserT
  :: MonadJSM m
  => BrowserT ext m a
  -> m a
runBrowserT f = do
  b <- liftJSM getBrowser
  case b of
    Nothing -> error "Unable to detect browser" -- TODO
    Just b' -> runReaderT (unBrowserT f) b'

mapBrowserT
  :: (forall x. m x -> n x)
  -> BrowserT ext m a
  -> BrowserT ext n a
mapBrowserT f (BrowserT x) = BrowserT $ mapReaderT f x

class HasBrowser m where
  askBrowser :: m Browser

unBrowser :: Browser -> JSVal
unBrowser = \case
  Browser_Chrome c -> c
  Browser_Firefox f -> f

instance Monad m => HasBrowser (BrowserT ext m) where
  askBrowser = BrowserT ask
