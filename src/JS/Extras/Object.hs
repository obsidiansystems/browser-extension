{-| Description: Constructing and manipulating javascript objects -}
module JS.Extras.Object where

import Language.Javascript.JSaddle

-- | Turn a single key, value pair into a javascript object
singleton :: (ToJSString a, ToJSVal b) => a -> b -> JSM Object
singleton k v = toObject [(k, v)]

-- | Turn a set of key, value pairs into a javascript object
toObject :: (ToJSString a, ToJSVal b) => [(a, b)] -> JSM Object
toObject args = do
  o <- create
  let mk (k, v) = do
        v' <- toJSVal v
        setProp (toJSString k) v' o
  mapM_ mk args
  pure o

doNothing :: JSCallAsFunction
doNothing = fun $ \_ _ _ -> pure ()

lookup ::JSString -> Object -> JSM (Maybe JSVal)
lookup k o = do
  result <- getProp k o
  resultIsUndefined <- valIsUndefined result
  pure $ if resultIsUndefined then Nothing else Just result
