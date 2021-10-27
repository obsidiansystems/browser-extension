{-| Description: Constructing and manipulating javascript objects -}
module JS.Extras.Object where

import Control.Monad
import Language.Javascript.JSaddle

-- | Turn a single key, value pair into a javascript object
singleton :: (ToJSString a, ToJSVal b, MonadJSM m) => a -> b -> m Object
singleton k v = toObject [(k, v)]

-- | Turn a set of key, value pairs into a javascript object
toObject :: (MonadJSM m, ToJSString a, ToJSVal b) => [(a, b)] -> m Object
toObject args = liftJSM $ do
  o <- create
  let mk (k, v) = do
        v' <- toJSVal v
        setProp (toJSString k) v' o
  mapM_ mk args
  pure o

fromObject :: MonadJSM m => Object -> m [(JSString, JSVal)]
fromObject o = liftJSM $ do
  keys <- listProps o
  forM keys $ \k -> do
    v <- unsafeGetProp k o
    pure (k, v)

doNothing :: JSCallAsFunction
doNothing = fun $ \_ _ _ -> pure ()

lookup :: MonadJSM m => JSString -> Object -> m (Maybe JSVal)
lookup k o = liftJSM $ do
  result <- getProp k o
  resultIsUndefined <- valIsUndefined result
  resultIsNull <- valIsNull result
  pure $ if resultIsUndefined || resultIsNull then Nothing else Just result

toMaybe :: MonadJSM m => JSVal -> m (Maybe JSVal)
toMaybe a = liftJSM $ do
  resultIsUndefined <- valIsUndefined a
  resultIsNull <- valIsNull a
  pure $ if resultIsUndefined || resultIsNull then Nothing else Just a
