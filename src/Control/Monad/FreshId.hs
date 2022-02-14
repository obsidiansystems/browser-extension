{-|
Module: Control.Monad.FreshId
Description: Monad providing a supply of unique identifiers
-}
{-# Language CPP #-}
{-# Language UndecidableInstances #-}
module Control.Monad.FreshId
  ( FreshId
  , MonadFreshId (..)
  , FreshIdT(..)
  , runFreshIdT
  , freshIdFromJSString
  , freshIdToJSString
  ) where

import Control.Monad.Morph
import Control.Monad.Reader
import Control.Monad.Ref
import Control.Monad.State
import qualified Control.Monad.State.Strict as Strict
import qualified Data.Aeson as Aeson
import GHC.Generics
import Data.IORef
import Data.Text (Text)
import qualified Data.Text as T
import Language.Javascript.JSaddle
import Text.Read (readMaybe)

import Reflex
import Reflex.Dom.Core
import Reflex.Host.Class

-- | A unique identifier with respect to the 'runFreshIdT' in which it was generated
newtype FreshId = FreshId Integer
  deriving (Eq, Ord, Show, Read, Generic, Aeson.ToJSONKey, Aeson.FromJSONKey)

instance Aeson.ToJSON FreshId
instance Aeson.FromJSON FreshId

-- | Members of this class can request new identifiers that are unique in the action
-- in which they are obtained (i.e., all calls to 'getNextFreshId' in a given 'runFreshIdT'
-- will produce unique results)
class Monad m => MonadFreshId m where
  getNextFreshId :: m FreshId
  default getNextFreshId :: (MonadTrans t, MonadFreshId n, m ~ t n) => m FreshId
  getNextFreshId = lift getNextFreshId

-- | A monad transformer that internally keeps track of the next 'FreshId'
newtype FreshIdT m a = FreshIdT { unFreshIdT :: ReaderT (IORef FreshId) m a }
  deriving
    ( Functor
    , Applicative
    , Monad
    , DomBuilder t
    , HasDocument
    , MFunctor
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
    , PerformEvent t
    , PostBuild t
    , Prerender t
    , TriggerEvent t
    )

instance MonadFreshId m => MonadFreshId (BehaviorWriterT t x m)
instance MonadFreshId m => MonadFreshId (DynamicWriterT t w m)
instance MonadFreshId m => MonadFreshId (EventWriterT t x m)
instance MonadFreshId m => MonadFreshId (PostBuildT t m)
instance MonadFreshId m => MonadFreshId (QueryT t q m)
instance MonadFreshId m => MonadFreshId (ReaderT x m)
instance MonadFreshId m => MonadFreshId (RequesterT t request response m)
instance MonadFreshId m => MonadFreshId (StateT w m)
instance MonadFreshId m => MonadFreshId (StaticDomBuilderT t m)
instance MonadFreshId m => MonadFreshId (Strict.StateT w m)
instance MonadFreshId m => MonadFreshId (TriggerEventT t m)

instance Adjustable t m => Adjustable t (FreshIdT m) where
  runWithReplace (FreshIdT a) e = FreshIdT $ runWithReplace a $ fmap unFreshIdT e
  traverseIntMapWithKeyWithAdjust f m e = FreshIdT $ traverseIntMapWithKeyWithAdjust (\k v -> unFreshIdT $ f k v) m e
  traverseDMapWithKeyWithAdjust f m e = FreshIdT $ traverseDMapWithKeyWithAdjust (\k v -> unFreshIdT $ f k v) m e
  traverseDMapWithKeyWithAdjustWithMove f m e = FreshIdT $ traverseDMapWithKeyWithAdjustWithMove (\k v -> unFreshIdT $ f k v) m e

-- | Runs a 'FreshIdT' action
runFreshIdT :: MonadIO m => FreshIdT m a -> m a
runFreshIdT a = do
  ref <- liftIO $ newIORef $ FreshId 0
  runReaderT (unFreshIdT a) ref

instance MonadIO m => MonadFreshId (FreshIdT m) where
  getNextFreshId = FreshIdT $ do
    ref <- ask
    liftIO $ newFreshId ref

newFreshId :: IORef FreshId -> IO FreshId
newFreshId ref = atomicModifyIORef' ref $ \(FreshId n) -> (FreshId $ succ n, FreshId n)

-- | Convert a 'FreshId' to a javascript string, for use as an object key, for example
freshIdToJSString :: FreshId -> JSString
freshIdToJSString = textToStr . freshIdToText

-- | Try to convert a javascript string to a 'FreshId'
freshIdFromJSString :: JSString -> Maybe FreshId
freshIdFromJSString = freshIdFromText . strToText

-- | Convert a 'FreshId' to text
freshIdToText :: FreshId -> Text
freshIdToText = T.pack . show

-- | Try to convert some text to a 'FreshId' 
freshIdFromText :: Text -> Maybe FreshId
freshIdFromText = readMaybe . T.unpack
