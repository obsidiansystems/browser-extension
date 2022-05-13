{-|
  Description:
    Bindings to the extension storage api. See the documentation
    <https://developer.chrome.com/docs/extensions/reference/storage/ here>.
-}
{-# Language CPP #-}
{-# Language JavaScriptFFI #-}
module Web.Browser.Extension.Storage
  ( HasStorage(..)

  , Storage(..)
  , HasExplicitStorage(..)
  , ExplicitStorageT(..)
  , runExplicitStorageT
  ) where

import Control.Monad.Trans.Except
import Control.Monad.Trans.Maybe
import Control.Monad.Reader
import Reflex.DynamicWriter.Base (DynamicWriterT)
import Reflex.EventWriter.Base (EventWriterT)

import Language.Javascript.JSaddle

-- | Get and set stored values
class HasStorage m where
  set :: Object -> m ()
  get :: JSString -> m (Maybe JSVal)
  clear :: m ()

class HasExplicitStorage m where
  askStorage :: m Storage

newtype ExplicitStorageT m a = ExplicitStorageT { unExplicitStorageT :: ReaderT Storage m a }
  deriving (Monad, Applicative, Functor, MonadJSM
#ifndef ghcjs_HOST_OS
           , MonadIO
#endif
           )

runExplicitStorageT :: MonadJSM m => Storage -> ExplicitStorageT m a -> m a
runExplicitStorageT s a = runReaderT (unExplicitStorageT a) s

instance Monad m => HasExplicitStorage (ExplicitStorageT m) where
  askStorage = ExplicitStorageT ask

instance (Monad m, MonadJSM m) => HasStorage (ExplicitStorageT m) where
  get s = do
    storage <- askStorage
    liftJSM $ _storage_get storage s
  set o = do
    storage <- askStorage
    liftJSM $ _storage_set storage o
  clear = do
    storage <- askStorage
    liftJSM $ _storage_clear storage

data Storage = Storage
  { _storage_set :: Object -> JSM ()
  , _storage_get :: JSString -> JSM (Maybe JSVal)
  , _storage_clear :: JSM ()
  }

instance (HasStorage m, Monad m) => HasStorage (ReaderT e m) where
  get = lift . get
  set = lift . set
  clear = lift clear

instance (HasStorage m, Monad m) => HasStorage (ExceptT e m) where
  get = lift . get
  set = lift . set
  clear = lift clear

instance (HasStorage m, Monad m) => HasStorage (MaybeT m) where
  get = lift . get
  set = lift . set
  clear = lift clear

instance (HasStorage m, Monad m) => HasStorage (EventWriterT t w m) where
  get = lift . get
  set = lift . set
  clear = lift clear

instance (HasStorage m, Monad m) => HasStorage (DynamicWriterT t w m) where
  get = lift . get
  set = lift . set
  clear = lift clear

instance (HasExplicitStorage m, Monad m) => HasExplicitStorage (ReaderT e m) where
  askStorage = lift askStorage

instance (HasExplicitStorage m, Monad m) => HasExplicitStorage (ExceptT e m) where
  askStorage = lift askStorage

instance (HasExplicitStorage m, Monad m) => HasExplicitStorage (MaybeT m) where
  askStorage = lift askStorage

instance (HasExplicitStorage m, Monad m) => HasExplicitStorage (EventWriterT t w m) where
  askStorage = lift askStorage

instance (HasExplicitStorage m, Monad m) => HasExplicitStorage (DynamicWriterT t w m) where
  askStorage = lift askStorage
