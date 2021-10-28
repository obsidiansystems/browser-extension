{-# Language PolyKinds #-}
{-# Language TemplateHaskell #-}
{-# Language UndecidableInstances #-}
{-# Language UndecidableSuperClasses #-}
module Web.Browser.Extension where

import Data.Aeson
import qualified Data.Aeson as Aeson
import Data.Aeson.GADT.TH
import Data.Constraint.Extras
import Data.Constraint.Forall
import Data.Proxy
import Data.Some
import Data.Text (Text)
import Language.Javascript.JSaddle
import Language.Javascript.JSaddle.Native.Internal
-- import Web.Browser.Extension.Message

class
  ( Has FromJSON (PublicRequest d)
  , Has ToJSON (PublicRequest d)
  , forall a. ToJSON (PublicRequest d a)
  , Has FromJSON (InternalRequest d)
  , Has ToJSON (InternalRequest d)
  , forall a. ToJSON (InternalRequest d a)
  , ForallF ToJSON (InternalRequest d)
  , FromJSON (Some (InternalRequest d))
  , FromJSON (Some (PublicRequest d))
  )
  => Extension d where
  -- | public requests come from web pages via content script. They should be untrusted by default
  type PublicRequest d :: * -> *
  -- | requests that are internal to the extension. note that any component with an onMessage handler, including a content script, can observe requests
  type InternalRequest d :: * -> *

data ExtensionRequests ext a where
  ExtensionRequests_Public :: PublicRequest ext a -> ExtensionRequests ext a
  ExtensionRequests_Internal :: InternalRequest ext a -> ExtensionRequests ext a

instance (ArgDict c (PublicRequest d), ArgDict c (InternalRequest d)) => ArgDict c (ExtensionRequests d) where
  type ConstraintsFor (ExtensionRequests d) c = (ConstraintsFor (PublicRequest d) c, ConstraintsFor (InternalRequest d) c)
  argDict = \case
    ExtensionRequests_Public x -> argDict x
    ExtensionRequests_Internal x -> argDict x

instance (ToJSON (PublicRequest ext a), ToJSON (InternalRequest ext a)) => ToJSON (ExtensionRequests ext a) where
  toJSON = \case
    ExtensionRequests_Public x -> toJSON ("public"::Text, toJSON x)
    ExtensionRequests_Internal x -> toJSON ("private"::Text, toJSON x)

instance (Extension ext) => FromJSON (Some (ExtensionRequests ext)) where
  parseJSON v = do
    (tag :: Text, rest) <- parseJSON v
    case tag of
      "public" -> do
        Some x <- parseJSON rest
        return (Some (ExtensionRequests_Public x))
      "private" -> do
        Some x <- parseJSON rest
        return (Some (ExtensionRequests_Internal x))
      _ -> fail "Request appears neither public nor private"

-- runBackground
--   :: forall ext m. (Extension ext, HasOnMessage m)
--   => Proxy ext
--   -> (forall x. PublicRequest ext x -> JSM x)
--   -> (forall x. InternalRequest ext x -> JSM x)
--   -> m ()
-- runBackground _ pub priv = onMessage $ \v -> do
--   jsonValue :: Aeson.Value <- valueToJSONValue v
--   let reqs :: Aeson.Result (Some (ExtensionRequests ext)) = fromJSON jsonValue
--   case reqs of
--     Aeson.Success (Some x) -> do
--       has @ToJSON x $ jsonValueToValue =<< Aeson.toJSON <$> f x
--   where
--     f :: ExtensionRequests ext a -> JSM a
--     f = \case
--       ExtensionRequests_Public r -> pub r
--       ExtensionRequests_Internal r -> priv r
