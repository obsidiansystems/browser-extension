-- {-# LANGUAGE DeriveGeneric #-}
-- {-# LANGUAGE FlexibleContexts #-}
-- {-# LANGUAGE LambdaCase #-}
-- {-# LANGUAGE QuantifiedConstraints #-}
-- {-# LANGUAGE RankNTypes #-}
-- {-# LANGUAGE RecursiveDo #-}
-- {-# LANGUAGE ScopedTypeVariables #-}
-- {-# LANGUAGE TypeApplications #-}
-- {-# LANGUAGE TypeFamilies #-}
-- {-# LANGUAGE UndecidableInstances #-}
module Reflex.Requester.Tagged
  ( TaggedRequest (..)
  , TaggedResponse (..)
  , mkTaggedResponse
  , tagRequests
  ) where

import Control.Monad.Fix (MonadFix)
import Data.Aeson
import Data.Constraint.Forall
import Data.Constraint.Extras
import Data.Functor.Identity
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Some
import qualified Data.Text as T
import Data.Text (Text)
import Data.Typeable
import GHC.Generics
import Reflex

-- | A request tagged with an identifier
data TaggedRequest = TaggedRequest Int Value
  deriving (Typeable, Generic)

instance FromJSON TaggedRequest
instance ToJSON TaggedRequest

-- | A response tagged with an identifier matching the one in the 'TaggedRequest'. The identifier is the first argument.
data TaggedResponse = TaggedResponse Int Value
  deriving (Typeable, Generic)

instance FromJSON TaggedResponse
instance ToJSON TaggedResponse

-- | Constructs a response for a given request, and handles the
-- decoding/encoding and tagging steps internal to TaggedRequest and
-- TaggedResponse.
mkTaggedResponse
  :: (Monad m, FromJSON (Some f), Has ToJSON f)
  => TaggedRequest
  -> (forall a. f a -> m a)
  -> m (Either String TaggedResponse)
mkTaggedResponse (TaggedRequest reqId v) f = case fromJSON v of
  Success (Some a) -> do
    rsp <- f a
    pure $ Right $ TaggedResponse reqId (has @ToJSON a $ toJSON rsp)
  Error err -> pure $ Left err

-- | This function transforms a request 'Event' into an 'Event' of
-- 'TaggedRequest's (the indexed wire format used to transmit requests). It
-- expects to receive an 'Event' of 'TaggedResponse', the corresponding
-- response wire format, which it will transform into an "untagged" response.
--
-- @
--   requests  --> |-------------| --> tagged requests
--     ↗           |             |                 ↘
-- Client          | tagRequests |                Server
--     ↖           |             |                 ↙
--   responses <-- |-------------| <-- tagged responses
-- @
--
-- This function is provided so that you can use a single websocket for
-- multiple purposes without reimplementing the functionality of
-- 'performWebSocketRequests'. For instance, you might have a websocket split
-- into two "channels," one for these tagged API requests and another for data
-- being pushed from the server.
--
tagRequests
  :: forall req t m.
     ( Applicative m
     , Has FromJSON req
     , Monad m
     , MonadFix m
     , Reflex t
     , MonadHold t m
     , ForallF ToJSON req
     , Has ToJSON req
     )
  => Event t (RequesterData req)
  -> Event t [TaggedResponse]
  -> m ( Event t [TaggedRequest]
       , Event t (RequesterData Identity)
       )
tagRequests req rsp = do
  rec (matchedReq, matchedRsp) <- matchResponseMapWithRequests enc req $
        ffor rsp $ \rsps -> Map.fromList $ ffor rsps $ \(TaggedResponse t v) -> (t, v)
      let wireReq = fmap (Map.elems . Map.mapMaybeWithKey (\t v -> case fromJSON v of
            Success (r :: Value) -> Just $ TaggedRequest t r
            _ -> Nothing)) matchedReq
  pure (wireReq, matchedRsp)
  where
    enc :: forall a. req a -> (Value, Value -> Identity a)
    enc r =
      ( whichever @ToJSON @req @a $ toJSON r
      , \x -> case has @FromJSON r $ fromJSON x of
        Success s-> Identity s
        Error e -> fixThisError e -- Left $ T.pack e
      )

{-# WARNING fixThisError "This needs to be fixed" #-}
fixThisError = error

