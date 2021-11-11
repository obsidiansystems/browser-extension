{-|
  Description:
    Tag requests with an index that is preserved by the responder.

  The tagger allows requests and responses to be matched in circumstances where
  the protocol doesn't itself provide that information. When using XHR, for
  example, you know that a response belongs to a particular request because
  it's a field of the same XMLHttpRequest object. With websockets, on the other
  hand, you have a stream of requests and a stream of responses with no
  inherent matching mechanism.
-}
module Reflex.Requester.Tagged
  ( TaggedRequest (..)
  , TaggedResponse (..)
  , mkTaggedResponse
  , tagRequests
  ) where

import Control.Monad.Fix (MonadFix)
import Data.Aeson
import Data.Constraint.Extras
import Data.Constraint.Forall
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
  -> (forall a. f a -> m (r, a))
  -> m (Either String (r, TaggedResponse))
mkTaggedResponse (TaggedRequest reqId v) f = case fromJSON v of
  Success (Some a) -> do
    (r, rsp) <- f a
    pure $ Right $ (r, TaggedResponse reqId (has @ToJSON a $ toJSON rsp))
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
-- 'Reflex.Dom.GadtApi.WebSocket.performWebSocketRequests'. For instance, you
-- might have a websocket split into two "channels," one for these tagged API
-- requests and another for data being pushed from the server.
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
       , Event t (RequesterData (Either Text))
       )
tagRequests req rsp = do
  rec (matchedReq, matchedRsp) <- matchResponseMapWithRequests enc req $
        ffor rsp $ \rsps -> Map.fromList $ ffor rsps $ \(TaggedResponse t v) -> (t, v)
      let wireReq = fmap (Map.elems . Map.mapMaybeWithKey (\t v -> case fromJSON v of
            Success (r :: Value) -> Just $ TaggedRequest t r
            _ -> Nothing)) matchedReq
  pure (wireReq, matchedRsp)
  where
    enc :: forall a. req a -> (Value, Value -> Either Text a)
    enc r =
      ( whichever @ToJSON @req @a $ toJSON r
      , \x -> case has @FromJSON r $ fromJSON x of
        Success s-> Right s
        Error e -> Left $ T.pack e
      )
