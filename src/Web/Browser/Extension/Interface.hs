{-|
  Description:
    Class used to configure the cross-component API for a particular extension.
-}
{-# Language CPP #-}
{-# Language UndecidableInstances #-}
{-# Language UndecidableSuperClasses #-}
module Web.Browser.Extension.Interface where

import Data.Aeson (FromJSON(..), ToJSON(..))
import Data.Constraint.Extras
import Data.Constraint.Forall
import Data.GADT.Compare
import Data.Some
import Data.Text (Text)

-- * Extension interface

-- | This class defines the types of requests that the extension supports.
-- @publicRequest@s are those originating from the user's webpage (forwarded to
-- the extension by the content script).  @internalRequest@s are those sent by
-- trusted components of the extension (e.g., the popup).
class
  ( Has FromJSON publicRequest
  , Has ToJSON publicRequest
  , forall a. ToJSON (publicRequest a)
  , ForallF ToJSON publicRequest
  , FromJSON (Some publicRequest)
  , Has FromJSON internalRequest
  , Has ToJSON internalRequest
  , forall a. ToJSON (internalRequest a)
  , ForallF ToJSON internalRequest
  , FromJSON (Some internalRequest)
  )
  => Extension publicRequest internalRequest

-- | A type that can be serialized that combines the public and private
-- requests
data Requests public private a where
  Requests_Public :: public a -> Requests public private a
  Requests_Internal :: private a -> Requests public private a

instance (ArgDict c public, ArgDict c private) => ArgDict c (Requests public private) where
  type ConstraintsFor (Requests public private) c = (ConstraintsFor public c, ConstraintsFor private c)
  argDict = \case
    Requests_Public x -> argDict x
    Requests_Internal x -> argDict x

instance (ToJSON (public a), ToJSON (private a)) => ToJSON (Requests public private a) where
  toJSON = \case
    Requests_Public x -> toJSON ("public"::Text, toJSON x)
    Requests_Internal x -> toJSON ("private"::Text, toJSON x)

instance (Extension public private) => FromJSON (Some (Requests public private)) where
  parseJSON v = do
    (tag :: Text, rest) <- parseJSON v
    case tag of
      "public" -> do
        Some x <- parseJSON rest
        return (Some (Requests_Public x))
      "private" -> do
        Some x <- parseJSON rest
        return (Some (Requests_Internal x))
      _ -> fail "Request appears neither public nor private"

instance (GEq public, GEq private) => GEq (Requests public private) where
  geq (Requests_Public a) (Requests_Public b) = geq a b
  geq (Requests_Internal a) (Requests_Internal b) = geq a b
  geq _ _ = Nothing

instance (GCompare public, GCompare private) => GCompare (Requests public private) where
  gcompare (Requests_Public a) (Requests_Public b) = gcompare a b
  gcompare (Requests_Internal a) (Requests_Internal b) = gcompare a b
  gcompare (Requests_Public _) (Requests_Internal _) = GLT
  gcompare _ _ = GGT
