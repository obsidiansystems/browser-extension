{-# Language CPP #-}
{-# Language UndecidableInstances #-}
{-|
  Description:
    Logging from an extension.

  'Event'-based logging tools. If you need to log something "immediately" see
  'logNow' and similar - these use 'PostBuild'.
-}
module Web.Browser.Extension.Log where

import Control.Monad.Ref
import Control.Monad.State
import qualified Control.Monad.State.Strict as Strict
import Control.Monad.Trans.Reader
import Data.Text
#ifndef ghcjs_HOST_OS
import Language.Javascript.JSaddle
#endif
import Prelude hiding (log)
import Reflex
import Reflex.Dom.Core
import Reflex.Host.Class

-- | Log severity levels
data Level = Level_Info | Level_Debug | Level_Warning | Level_Error
  deriving (Show, Read, Eq, Ord)

-- | A log message with severity
data Log = Log { _log_level :: Level, _log_message :: Text }

-- | Class for things that can log
class (Monad m, Reflex t) => HasLog t m where
  log :: Event t Log -> m ()
  default log :: (f m' ~ m, MonadTrans f, HasLog t m') => Event t Log -> m ()
  log = lift . log

instance HasLog t m => HasLog t (BehaviorWriterT t w m)
instance HasLog t m => HasLog t (DynamicWriterT t w m)
instance HasLog t m => HasLog t (EventWriterT t w m)
instance HasLog t m => HasLog t (PostBuildT t m)
instance HasLog t m => HasLog t (QueryT t q m)
instance HasLog t m => HasLog t (ReaderT r m)
instance HasLog t m => HasLog t (RequesterT t request response m)
instance HasLog t m => HasLog t (StateT w m)
instance HasLog t m => HasLog t (Strict.StateT w m)
instance HasLog t m => HasLog t (StaticDomBuilderT t m)
instance HasLog t m => HasLog t (TriggerEventT t m)

-- | Convenient debug logger
debug :: (Reflex t, HasLog t m) => Event t Text -> m ()
debug = log . fmap (Log Level_Debug)

-- | Convenient warning logger
warn :: (Reflex t, HasLog t m) => Event t Text -> m ()
warn = log . fmap (Log Level_Warning)

-- | Convenient error logger
err :: (Reflex t, HasLog t m) => Event t Text -> m ()
err = log . fmap (Log Level_Error)

-- | Convenient info logger
info :: (Reflex t, HasLog t m) => Event t Text -> m ()
info = log . fmap (Log Level_Info)

-- | Log something "immediately" (on post-build)
logNow :: (PostBuild t m, HasLog t m) => Log -> m ()
logNow l = do
  pb <- getPostBuild
  log $ l <$ pb

-- | Log a debug message on post-build
debugNow :: (PostBuild t m, HasLog t m) => Text -> m ()
debugNow = logNow . Log Level_Debug

-- | Log a warning message on post-build
warnNow :: (PostBuild t m, HasLog t m) => Text -> m ()
warnNow = logNow . Log Level_Warning

-- | Log an error message on post-build
errNow :: (PostBuild t m, HasLog t m) => Text -> m ()
errNow = logNow . Log Level_Error

-- | Log an info message on post-build
infoNow :: (PostBuild t m, HasLog t m) => Text -> m ()
infoNow = logNow . Log Level_Info

-- | Convert a log level to a text prefix
levelPrefix :: Level -> Text
levelPrefix = \case
  Level_Info -> "[Info] "
  Level_Debug -> "[Debug] "
  Level_Warning -> "[Warning] "
  Level_Error -> "[Error] "

-- | Display a log message with a severity prefix
displayWithLevel :: Log -> Text
displayWithLevel (Log level msg) = levelPrefix level <> msg

-- | An 'Event'-based logger
newtype Logger t m a = Logger
  { unLogger ::
      EventWriterT t [Log] m a
  }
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
    , NotReady t
    , PostBuild t
    , Prerender js t
    , TriggerEvent t
    , HasDocument
    , MonadTrans
    , PerformEvent t
    , HasJSContext
    )

instance (Adjustable t m, MonadHold t m, MonadFix m) => Adjustable t (Logger t m) where
  runWithReplace a e = Logger $ runWithReplace (unLogger a) (unLogger <$> e)
  traverseDMapWithKeyWithAdjust f m e = Logger $ traverseDMapWithKeyWithAdjust (\k v -> unLogger $ f k v) m e
  traverseIntMapWithKeyWithAdjust f m e = Logger $ traverseIntMapWithKeyWithAdjust (\k v -> unLogger $ f k v) m e
  traverseDMapWithKeyWithAdjustWithMove f m e = Logger $ traverseDMapWithKeyWithAdjustWithMove (\k v -> unLogger $ f k v) m e

-- | Run the 'Event'-based logger
runLogger
  :: (Monad m, Reflex t)
  => Logger t m a
  -> m (a, Event t [Log])
runLogger = runEventWriterT . unLogger

instance (Reflex t, Monad m) => HasLog t (Logger t m) where
  log = Logger . tellEvent . fmap (:[])
