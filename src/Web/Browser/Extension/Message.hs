{-|
  Description:
    Bindings to the extension message passing api. See the documentation
    <https://developer.chrome.com/docs/extensions/mv2/messaging/ here>.
-}
{-# Language CPP #-}
{-# Language UndecidableInstances #-}

module Web.Browser.Extension.Message
  ( HasPublicHandler(..)
  , HasPrivateHandler(..)
  , HasSendMessage(..)
  , HasPublicMessage(..)
  , crossoverMessageHandler
  ) where

import Control.Monad.Fix
import Data.Dependent.Sum
import Data.Functor.Identity
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Monoid (First(..))
import Data.Some
import Data.Text (Text)
import Data.Traversable
import Reflex
import Web.Browser.Extension.Popup

-- | Class for things that can send a private message to another browser
-- extension component. Typically this is a message from the popup to the
-- background script.
class HasSendMessage t private m | m -> private where
  -- | Send a message to a listening extension. Can be invoked from a popup.
  sendMessage :: Event t (private a) -> m (Event t (Either Text a))

-- | This is mainly used for testing the public api (see 'Web.Browser.Extension.Simulator.PageT', which
-- simulates the content script).
class HasPublicMessage t pub m | m -> pub where
  sendPublicMessage :: Event t (pub a) -> m (Event t (Either Text a))

-- | The background script runs this handler to respond to public api requests
-- (i.e., those originating from the content script). The request values and
-- responses are wrapped in a traversable functor that should mostly be
-- ignored: just 'traverse' over to preserve it in the result.
class HasPublicHandler t public m | m -> public t where
  onPublicMessage
    :: (forall p. Traversable p => Event t (p (Some public)) -> m (Event t (p (DSum public Identity))))
    -> m ()

-- | The background script runs this handler to respond to private api requests
-- (i.e., those originating from popups).  The request values and responses are
-- wrapped in a traversable functor that should mostly be ignored: just
-- 'traverse' over to preserve it in the result.
class HasPrivateHandler t private m | m -> private t where
  onPrivateMessage
    :: (forall p. Traversable p => Event t (p (Some private)) -> m (Event t (p (DSum private Identity))))
    -> m ()

-- | This function combines a public and private handler in such a way as to
-- allow public api requests to wait on information from a private api run in a
-- popup context.
--
-- Specifically, what this function allows is for the content script to send a
-- public api request that launches a popup window. The popup window does some
-- work and then makes a private request that provides the information
-- necessary to construct a response for the public request that initially
-- triggered the popup.
--
-- See a usage example in 'Web.Browser.Extension.Example.bg'
crossoverMessageHandler
  :: forall t pub priv m.
    ( MonadFix m
    , RequestPopup t m
    , TriggerEvent t m
    , MonadHold t m
    , PerformEvent t m
    , HasPrivateHandler t priv m
    , HasPublicHandler t pub m
    )
  => ((PopupId -> IO ()) -> Some pub -> Performable m (DSum pub (Either PopupId)))
  -- ^ The public handler takes two arguments: the first is an action that
  -- requests a popup window. It takes a 'PopupId' so that the window can be
  -- identified.  The second argument is the public request.  This handler
  -- constructs @Either PopupIda@ where @Right a@ is the response to an api
  -- that doesn't need to wait for a popup, and @Left PopupId@ is the
  -- identifier of the popup this request is waiting on.
  -> (((PopupId, DSum pub Identity) -> IO ()) -> Some priv -> Performable m (DSum priv Identity))
  -- ^ The private handler takes two arguments: the first is a way to send a
  -- response to a waiting public api. Generally, the 'PopupId' will have to be
  -- part of the definition of the private api so that it can be passed to this
  -- function. This function must produce responses for both the private api
  -- request and for the waiting public api.
  -> m ()
crossoverMessageHandler handlePublic handlePrivate = do
  (popupE, triggerPopup) <- newTriggerEvent
  (popupRspE, triggerPopupRsp) :: (Event t (PopupId, DSum pub Identity), (PopupId, DSum pub Identity) -> IO ()) <- newTriggerEvent
  onPrivateMessage $ \x -> do
    performEvent $ ffor x $ \rs -> for rs $ handlePrivate triggerPopupRsp
  onPublicMessage $ \x -> do
    syncResults <- performEvent $ runSync (handlePublic triggerPopup) <$> x
    let (ready, waiting) = readyAndWaiting syncResults
    rec w :: Dynamic t (Map (First PopupId) (p (Some pub))) <- foldDyn ($) Map.empty $ mergeWith (.)
          [ uncurry Map.insert <$> waiting
          , Map.delete . fst <$> finished
          ]
        let finished = attachWithMaybe' (current w) popupRspE $ \m (key, rsp) ->
              let k = First (Just key)
              in case Map.lookup k m of
                  Nothing -> Nothing
                  Just p -> Just $ (k, rsp <$ p)
    return $ leftmost [ready, snd <$> finished]
  requestPopup $ Just <$> popupE
  where
    attachWithMaybe' a b f = attachWithMaybe f a b
    readyAndWaiting
      :: (Reflex t, Traversable p, Ord key)
      => Event t (p (DSum req (Either key)))
      -> (Event t (p (DSum req Identity)), Event t (First key, p (Some req)))
    readyAndWaiting syncResults =
      let ready = fforMaybe syncResults $ traverse $ \case
            k :=> Right v -> Just $ k :=> Identity v
            _ -> Nothing
          waiting = fforMaybe syncResults $ traverse $ \case
            k :=> Left x -> Just $ (First $ Just x, Some k)
            _ -> Nothing
      in (ready, fmap sequenceA waiting)
    runSync
      :: forall p m'. (Applicative m', Traversable p)
      => (Some pub -> m' (DSum pub (Either PopupId)))
      -> p (Some pub)
      -> m' (p (DSum pub (Either PopupId)))
    runSync f rs = for rs f
