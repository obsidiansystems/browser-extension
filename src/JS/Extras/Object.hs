module JS.Extras.Object where

import Language.Javascript.JSaddle

singleton :: (ToJSString a, ToJSVal b) => a -> b -> IO Object
singleton k v = toObject [(k, v)]

toObject :: (ToJSString a, ToJSVal b) => [(a, b)] -> IO Object
toObject args = do
  o <- create
  let mk (k, v) = do
        v' <- toJSVal v
        setProp (toJSString k) v' o
  mapM_ mk args
  pure o
