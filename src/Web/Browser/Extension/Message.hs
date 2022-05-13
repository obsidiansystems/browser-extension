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
  , crossoverMessageHandler'
  , Message(..)
  , MessageSender
  , newMessageSender
  , matchSenderId
  , matchSenderId_
  , getSenderUrl
  , getSenderUrl_
  , getWindowLocationHref
  ) where

import Control.Lens ((^.))
import Control.Monad.Trans
import Control.Monad.Fix
import Data.Dependent.Sum
import Data.Functor.Identity
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Monoid (First(..))
import Data.Some
import Data.Text (Text)
import Data.Traversable
import qualified JS.Extras.Object as Obj
import Language.Javascript.JSaddle
import Reflex
import Web.Browser.Extension.Popup

-- | A request along with information about the sender of the message.  See the
-- <https://developer.mozilla.org/en-US/docs/Mozilla/Add-ons/WebExtensions/API/runtime/MessageSender
-- docs> for more information about this object.
data Message req = Message
  { _message_sender :: MessageSender
  , _message_request :: Some req
  }

-- | The
-- <https://developer.mozilla.org/en-US/docs/Mozilla/Add-ons/WebExtensions/API/runtime/MessageSender
-- MessageSender> object, containing information about the provenance of a
-- @sendMessage@ request.
--
-- The constructor isn't exported because this value doesn't exist in the
-- simulator.
newtype MessageSender = MessageSender JSVal

-- | Construct a new 'MessageSender' from a javascript value
newMessageSender :: JSVal -> MessageSender
newMessageSender = MessageSender

-- | Match the @id@ field of a javascript object against the given id string
matchSenderId_ :: MakeObject this => this -> JSString -> JSM Bool
matchSenderId_ s idval = do
  o <- makeObject s
  mid <- Obj.lookup "id" o
  case mid of
    Nothing -> pure False
    Just senderId -> do
      str <- valToStr senderId
      pure $ str == idval

-- | Match the identifier provided by the sender with a particular identifier.
-- From the
-- <https://developer.mozilla.org/en-US/docs/Mozilla/Add-ons/WebExtensions/API/runtime/MessageSender
-- docs>:
--
-- "The ID of the extension that sent the message, if the message was sent by
-- an extension. If the sender set an ID explicitly using the applications key
-- in manifest.json, then id will have this value. Otherwise it will have the
-- ID that was generated for the sender."
--
-- Always returns 'True' in the simulator.
matchSenderId :: MonadJSM m => MessageSender -> JSString -> m Bool
#ifdef ghcjs_HOST_OS
matchSenderId (MessageSender s) idval = liftJSM $ matchSenderId_ s idval
#else
matchSenderId _ _ = pure True
#endif


-- | Look up the @url@ field of a javascript object.
getSenderUrl_ :: MakeObject this => this -> JSM (Maybe JSString)
getSenderUrl_ s =
  mapM valToStr =<< Obj.lookup "url" =<< makeObject s

-- | Returns the value of @window.location.href@
getWindowLocationHref :: JSM (Maybe JSString)
getWindowLocationHref =
  mapM valToStr =<< Obj.toMaybe =<< jsg ("window" :: JSString) ^. js ("location" :: JSString) ^. js ("href" :: JSString)

-- | Retrieve the url of the page hosting the script that sent a given message.
-- From the
-- <https://developer.mozilla.org/en-US/docs/Mozilla/Add-ons/WebExtensions/API/runtime/MessageSender
-- docs>:
--
-- "The URL of the page or frame hosting the script that sent the message.  If
-- the sender is a script running in an extension page (such as a background
-- page, an options page, or a browser action or page action popup), the URL
-- will be in the form
-- "moz-extension://<extension-internal-id>/path/to/page.html". If the sender
-- is a background script and you haven't included a background page, it will
-- be
-- "moz-extension://<extension-internal-id>/_generated_background_page.html".
-- If the sender is a script running in a web page (including content scripts
-- as well as normal page scripts), then url will be the web page URL. If the
-- script is running in an iframe, url will be the iframe's URL."
getSenderUrl :: MonadJSM m => MessageSender -> m (Maybe JSString)
#ifdef ghcjs_HOST_OS
getSenderUrl (MessageSender s) = liftJSM $ getSenderUrl_ s
#else
getSenderUrl _ = liftJSM $ getWindowLocationHref
#endif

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
    :: (forall p. Traversable p => Event t (p (Message public)) -> m (Event t (p (DSum public Identity))))
    -> m ()

-- | The background script runs this handler to respond to private api requests
-- (i.e., those originating from popups).  The request values and responses are
-- wrapped in a traversable functor that should mostly be ignored: just
-- 'traverse' over to preserve it in the result.
class HasPrivateHandler t private m | m -> private t where
  onPrivateMessage
    :: (forall p. Traversable p => Event t (p (Message private)) -> m (Event t (p (DSum private Identity))))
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
  => ((PopupId -> IO ()) -> Message pub -> Performable m (DSum pub (Either PopupId)))
  -- ^ The public handler takes two arguments: the first is an action that
  -- requests a popup window. It takes a 'PopupId' so that the window can be
  -- identified.  The second argument is the public request.  This handler
  -- constructs @Either PopupIda@ where @Right a@ is the response to an api
  -- that doesn't need to wait for a popup, and @Left PopupId@ is the
  -- identifier of the popup this request is waiting on.
  -> (((PopupId, DSum pub Identity) -> IO ()) -> Message priv -> Performable m (DSum priv Identity))
  -- ^ The private handler takes two arguments: the first is a way to send a
  -- response to a waiting public api. Generally, the 'PopupId' will have to be
  -- part of the definition of the private api so that it can be passed to this
  -- function. This function must produce responses for both the private api
  -- request and for the waiting public api.
  -> m ()
crossoverMessageHandler handlePublic handlePrivate = do
  popupE <- crossoverMessageHandler' handlePublic handlePrivate
  requestPopup $ Just <$> popupE

crossoverMessageHandler'
  :: forall t pub priv m.
    ( MonadFix m
    , TriggerEvent t m
    , MonadHold t m
    , PerformEvent t m
    , HasPrivateHandler t priv m
    , HasPublicHandler t pub m
    )
  => ((PopupId -> IO ()) -> Message pub -> Performable m (DSum pub (Either PopupId)))
  -> (((PopupId, DSum pub Identity) -> IO ()) -> Message priv -> Performable m (DSum priv Identity))
  -> m (Event t PopupId)
crossoverMessageHandler' handlePublic handlePrivate = do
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
  return popupE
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
      => (Message pub -> m' (DSum pub (Either PopupId)))
      -> p (Message pub)
      -> m' (p (DSum pub (Either PopupId)))
    runSync f rs = for rs f


instance (HasSendMessage t msg m, Monad m) => HasSendMessage t msg (EventWriterT t w m) where
  sendMessage = lift . sendMessage