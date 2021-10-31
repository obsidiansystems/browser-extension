{-# Language PolyKinds #-}
{-# Language TemplateHaskell #-}
{-# Language UndecidableInstances #-}
{-# Language UndecidableSuperClasses #-}
module Web.Browser.Extension where

import Data.Aeson
import Data.Constraint.Extras
import Data.Constraint.Forall
import Data.Some
import Data.Text (Text)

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

data ExtensionRequests public private a where
  ExtensionRequests_Public :: public a -> ExtensionRequests public private a
  ExtensionRequests_Internal :: private a -> ExtensionRequests public private a

instance (ArgDict c public, ArgDict c private) => ArgDict c (ExtensionRequests public private) where
  type ConstraintsFor (ExtensionRequests public private) c = (ConstraintsFor public c, ConstraintsFor private c)
  argDict = \case
    ExtensionRequests_Public x -> argDict x
    ExtensionRequests_Internal x -> argDict x

instance (ToJSON (public a), ToJSON (private a)) => ToJSON (ExtensionRequests public private a) where
  toJSON = \case
    ExtensionRequests_Public x -> toJSON ("public"::Text, toJSON x)
    ExtensionRequests_Internal x -> toJSON ("private"::Text, toJSON x)

instance (Extension public private) => FromJSON (Some (ExtensionRequests public private)) where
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

{-# WARNING fixThisError "Found a call to \"error\" that needs more graceful handling." #-}
fixThisError :: String -> a
fixThisError = error
