-----------------------------------------------------------------------------
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards   #-}
{-# LANGUAGE LambdaCase        #-}
-----------------------------------------------------------------------------
-- | Realtime: a channel is a 'Sub' ('channelSub'), with the listeners of
-- what it hears: changes of the database's rows, broadcasts of the
-- channel's clients, and the presence of its clients.
--
-- @
-- app = (component model update view)
--   { subs =
--       [ channelSub "todos" defaultChannelOptions
--           [ OnPostgresChanges (postgresChanges "todos") TodoChanged ]
--           ChannelChanged
--       ]
--   }
-- @
--
-- A channel's listeners are given when it subscribes: a channel has one
-- 'channelSub', with all of them.  'sendBroadcast', 'track' and 'untrack' send
-- on a channel a 'channelSub' subscribed to.
-----------------------------------------------------------------------------
module Supabase.Miso.Realtime
  ( -- * Channels
    channelSub
  , ChannelOptions (..)
  , defaultChannelOptions
  , ChannelStatus (..)
    -- * Listeners
  , Listener (..)
  , PostgresChanges (..)
  , postgresChanges
  , ChangeEvent (..)
  , Change (..)
    -- * Sending
  , sendBroadcast
  , httpSend
  , HttpSendOptions (..)
  , defaultHttpSendOptions
  , track
  , untrack
    -- * Channels and the socket
  , presenceState
  , getChannels
  , removeAllChannels
  , setAuth
  ) where
-----------------------------------------------------------------------------
import           Data.Foldable (forM_)
import           Data.IORef (newIORef, readIORef, writeIORef)
import qualified Data.Map.Strict as M
import           Data.Map.Strict (Map)
-----------------------------------------------------------------------------
import           Miso (Effect, Sink, Sub, withSink)
import           Miso.DSL hiding (Object (..))
import           Miso.JSON
import           Miso.String (MisoString, ms)
import           Miso.Subscription.Util (createSub)
-----------------------------------------------------------------------------
import           Supabase.Miso.Core
-----------------------------------------------------------------------------
-- | How a channel is set up.
data ChannelOptions
  = ChannelOptions
  { chBroadcastSelf :: Bool
  -- ^ Hear the broadcasts this client sends (False)
  , chBroadcastAck :: Bool
  -- ^ 'sendBroadcast' waits for the server to acknowledge (False)
  , chPresenceKey :: Maybe MisoString
  -- ^ This client's key in the presence state (a random one)
  , chPrivate :: Bool
  -- ^ A private channel, which Realtime Authorization (row level security
  -- of @realtime.messages@) guards (False)
  } deriving (Show, Eq)
-----------------------------------------------------------------------------
defaultChannelOptions :: ChannelOptions
defaultChannelOptions = ChannelOptions False False Nothing False
-----------------------------------------------------------------------------
instance ToJSVal ChannelOptions where
  toJSVal ChannelOptions {..} = do
    broadcast_ <- create
    setProp "self" chBroadcastSelf broadcast_
    setProp "ack" chBroadcastAck broadcast_
    config <- create
    setProp "broadcast" broadcast_ config
    forM_ chPresenceKey $ \key -> do
      presence <- create
      setProp "key" key presence
      setProp "presence" presence config
    setProp "private" chPrivate config
    params <- create
    setProp "config" config params
    toJSVal params
-----------------------------------------------------------------------------
-- | A channel's state, as @subscribe@ reports it.
data ChannelStatus
  = ChannelSubscribed
  | ChannelTimedOut
  | ChannelClosed
  | ChannelError MisoString
  -- ^ The channel could not subscribe (or a change could not be decoded)
  deriving (Show, Eq)
-----------------------------------------------------------------------------
-- | What a channel listens to.
data Listener action
  = OnPostgresChanges PostgresChanges (Change -> action)
  -- ^ Changes of rows (the table must be in the @supabase_realtime@
  -- publication); row level security chooses the rows a user hears of
  | OnBroadcast MisoString (Value -> action)
  -- ^ The payloads of an event the channel's clients broadcast
  | OnPresenceSync (Map MisoString [Value] -> action)
  -- ^ The presence state, at every change: each key's tracked states
  | OnPresenceJoin (MisoString -> [Value] -> action)
  -- ^ A key's new states
  | OnPresenceLeave (MisoString -> [Value] -> action)
  -- ^ A key's states that left
  | OnSystem (Value -> action)
  -- ^ The server's messages about the channel: for Postgres changes, an
  -- @extension@ @"postgres_changes"@ with @status@ @"ok"@ once changes
  -- are heard (which can be after 'ChannelSubscribed')
-----------------------------------------------------------------------------
-- | Which changes of rows: the event, the schema, the table (all of the
-- schema's, if none), and a filter (@"id=eq.1"@, @"list_id=in.(1,2)"@).
data PostgresChanges
  = PostgresChanges
  { pgEvent :: ChangeEvent
  , pgSchema :: MisoString
  , pgTable :: Maybe MisoString
  , pgFilter :: Maybe MisoString
  } deriving (Show, Eq)
-----------------------------------------------------------------------------
-- | Every change of a table of @public@.
postgresChanges :: MisoString -> PostgresChanges
postgresChanges table = PostgresChanges AnyEvent "public" (Just table) Nothing
-----------------------------------------------------------------------------
data ChangeEvent = AnyEvent | InsertEvent | UpdateEvent | DeleteEvent
  deriving (Show, Eq)
-----------------------------------------------------------------------------
changeEventName :: ChangeEvent -> MisoString
changeEventName = \case
  AnyEvent -> "*"
  InsertEvent -> "INSERT"
  UpdateEvent -> "UPDATE"
  DeleteEvent -> "DELETE"
-----------------------------------------------------------------------------
instance ToJSVal PostgresChanges where
  toJSVal PostgresChanges {..} = do
    o <- create
    setProp "event" (changeEventName pgEvent) o
    setProp "schema" pgSchema o
    forM_ pgTable $ \table -> setProp "table" table o
    forM_ pgFilter $ \filter_ -> setProp "filter" filter_ o
    toJSVal o
-----------------------------------------------------------------------------
-- | A change of a row.  Decode its rows with 'fromJSON'.
data Change
  = Change
  { changeEvent :: ChangeEvent
  -- ^ 'InsertEvent', 'UpdateEvent' or 'DeleteEvent'
  , changeSchema :: MisoString
  , changeTable :: MisoString
  , changeCommitTimestamp :: MisoString
  , changeNew :: Value
  -- ^ The row after (an empty object for a delete)
  , changeOld :: Value
  -- ^ The row before (an empty object for an insert): its primary key, or
  -- all of it when the table is @REPLICA IDENTITY FULL@
  } deriving (Show, Eq)
-----------------------------------------------------------------------------
instance FromJSON Change where
  parseJSON = withObject "Change" $ \o ->
    Change
      <$> (event =<< o .: "eventType")
      <*> o .: "schema"
      <*> o .: "table"
      <*> o .:? "commit_timestamp" .!= ""
      <*> o .:? "new" .!= emptyObject
      <*> o .:? "old" .!= emptyObject
    where
      event :: MisoString -> Parser ChangeEvent
      event = \case
        "INSERT" -> pure InsertEvent
        "UPDATE" -> pure UpdateEvent
        "DELETE" -> pure DeleteEvent
        other -> fail ("not a change event: " <> show other)
-----------------------------------------------------------------------------
-- | A channel, as a 'Sub': it subscribes with the listeners, reports its
-- state, and is removed when the component unmounts (or 'stopSub'), with
-- no more reports.
--
-- One 'channelSub' for a name: a second one reports a 'ChannelError'.  One
-- that starts as another of its name stops (a component that remounts)
-- waits for that one's channel to go.
channelSub
  :: MisoString
  -- ^ The channel's name: clients on the same name hear each other
  -> ChannelOptions
  -> [Listener action]
  -> (ChannelStatus -> action)
  -- ^ The channel's state: 'ChannelSubscribed' once it hears
  -> Sub model action
channelSub topic options listeners onStatus sink = createSub acquire release sink
  where
    -- the glue calls the callbacks until the channel is removed, then never:
    -- the app that stopped the Sub hears no more of it
    acquire = do
      let failed err = do
            sink (onStatus (ChannelError (errMessage err)))
            pure Nothing
      -- the channel of a channelSub of the same name that stopped (a
      -- component that remounts) goes first
      callGlue "closed" [topic] >>= \case
        Left err -> failed err
        Right _ -> do
          channelRef <- newIORef jsNull
          made <- mapM (listen sink onStatus (readIORef channelRef)) listeners
          status <- syncCallback2 $ \status_ err_ -> do
            name <- fromJSValUnchecked status_
            message <- errorMessage err_
            sink $ onStatus $ case (name :: MisoString) of
              "SUBSCRIBED" -> ChannelSubscribed
              "TIMED_OUT" -> ChannelTimedOut
              "CLOSED" -> ChannelClosed
              _ -> ChannelError (maybe name id message)
          let callbacks = status : map snd made
          -- at once, with no await (a Sub stopped while it awaited would
          -- not be released); the glue removes the channel when a listener
          -- or the subscription fails
          opened <- trySupabase $ withGlue $ \glue -> do
            args <- sequence [toJSVal topic, toJSVal options, toJSVal (map fst made), pure status]
            readAnswer =<< (glue # "open" $ args)
          case opened of
            Left err -> do
              mapM_ (freeFunction . Function) callbacks
              failed err
            Right answer -> do
              writeIORef channelRef (answerData answer)
              pure (Just (answerData answer, callbacks))
    release acquired = forM_ acquired $ \(channel, callbacks) -> do
      _ <- callGlue "remove" [channel]
      mapM_ (freeFunction . Function) callbacks
    errorMessage err_ = do
      isError <- not <$> ((||) <$> isUndefined err_ <*> isNull err_)
      -- (one with no message, or not a string, has the status's name)
      if isError
        then fromJSVal =<< err_ ! "message"
        else pure Nothing
-----------------------------------------------------------------------------
-- | A listener, for the channel's @on@: @[type, filter, callback]@, and
-- the callback (to free).  The channel is there once it is open.
listen :: Sink action -> (ChannelStatus -> action) -> IO JSVal -> Listener action -> IO (JSVal, JSVal)
listen sink onStatus channel = \case
  OnPostgresChanges changes f -> do
    filter_ <- toJSVal changes
    on "postgres_changes" filter_ =<< syncCallback1 (\payload -> do
      value <- fromJSValUnchecked payload
      sink $ case fromJSON value of
        Success change -> f change
        Error msg -> onStatus (ChannelError ("supabase-miso could not decode a change: " <> ms msg)))
  OnBroadcast event f -> do
    filter_ <- eventFilter event
    on "broadcast" filter_ =<< syncCallback1 (\message -> do
      payload <- fromJSValUnchecked =<< message ! "payload"
      sink (f payload))
  OnPresenceSync f -> do
    filter_ <- eventFilter "sync"
    on "presence" filter_ =<< syncCallback (do
      ch <- channel
      state <- fromJSValUnchecked =<< (ch # "presenceState" $ ())
      sink (f (presences state)))
  OnPresenceJoin f -> do
    filter_ <- eventFilter "join"
    on "presence" filter_ =<< syncCallback1 (\message -> do
      key <- fromJSValUnchecked =<< message ! "key"
      states <- fromJSValUnchecked =<< message ! "newPresences"
      sink (f key (list states)))
  OnPresenceLeave f -> do
    filter_ <- eventFilter "leave"
    on "presence" filter_ =<< syncCallback1 (\message -> do
      key <- fromJSValUnchecked =<< message ! "key"
      states <- fromJSValUnchecked =<< message ! "leftPresences"
      sink (f key (list states)))
  OnSystem f -> do
    filter_ <- create >>= toJSVal
    on "system" filter_ =<< syncCallback1 (\message -> do
      value <- fromJSValUnchecked message
      sink (f value))
  where
    on :: MisoString -> JSVal -> JSVal -> IO (JSVal, JSVal)
    on type_ filter_ callback = do
      t <- toJSVal type_
      spec <- toJSVal [t, filter_, callback]
      pure (spec, callback)
    eventFilter :: MisoString -> IO JSVal
    eventFilter event = do
      o <- create
      setProp "event" event o
      toJSVal o
-----------------------------------------------------------------------------
-- | A presence state, by key.
presences :: Value -> Map MisoString [Value]
presences = \case
  Object o -> M.map list o
  _ -> M.empty
-----------------------------------------------------------------------------
list :: Value -> [Value]
list = \case
  Array xs -> xs
  _ -> []
-----------------------------------------------------------------------------
-- | Broadcast an event, with a payload, to the clients of a channel a
-- 'channelSub' subscribed to.
sendBroadcast
  :: ToJSON payload
  => MisoString
  -- ^ The channel
  -> MisoString
  -- ^ The event
  -> payload
  -> action
  -- ^ Successful: sent (acknowledged, with 'chBroadcastAck')
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect parent props model action
sendBroadcast topic event payload =
  onChannel topic "send" $ object
    [ "type" .= ("broadcast" :: MisoString)
    , "event" .= event
    , "payload" .= toJSON payload
    ]
-----------------------------------------------------------------------------
-- | Broadcast an event over REST (not the channel's socket): to a channel
-- a 'channelSub' subscribed to, or to any channel, with no subscription.
-- @channel.httpSend(event, payload, options)@
httpSend
  :: ToJSON payload
  => MisoString
  -- ^ The channel
  -> MisoString
  -- ^ The event
  -> payload
  -- ^ Not 'Null': realtime-js needs a payload
  -> HttpSendOptions
  -> action
  -- ^ Successful: the server took it
  -> (SupabaseError -> action)
  -- ^ Errorful: the server's message (realtime-js gives no status)
  -> Effect parent props model action
httpSend topic event payload options successful errorful = withSink $ \sink ->
  callGlue "httpSend" (topic, hsPrivate options, event, toJSON payload, options)
    >>= sink . either errorful (const successful)
-----------------------------------------------------------------------------
-- | The options of 'httpSend'.
data HttpSendOptions
  = HttpSendOptions
  { hsPrivate :: Bool
  -- ^ A private channel, when there is no 'channelSub' of it (False)
  , hsTimeout :: Maybe Int
  -- ^ In milliseconds
  , hsPersist :: Maybe (Maybe Int)
  -- ^ Store the message (on a private channel), for its time to live in
  -- seconds (or the project's)
  } deriving (Show, Eq)
-----------------------------------------------------------------------------
defaultHttpSendOptions :: HttpSendOptions
defaultHttpSendOptions = HttpSendOptions False Nothing Nothing
-----------------------------------------------------------------------------
instance ToJSVal HttpSendOptions where
  toJSVal HttpSendOptions {..} = do
    o <- create
    forM_ hsTimeout $ \t -> setProp "timeout" t o
    forM_ hsPersist $ \case
      Nothing -> setProp "persist" True o
      Just ttl -> setProp "persist" (object [ "ttl" .= ttl ]) o
    toJSVal o
-----------------------------------------------------------------------------
-- | Track this client's state in the presence of a channel a 'channelSub'
-- subscribed to (with an 'OnPresenceSync' listener, or another presence
-- one).  Tracking again replaces it.
track
  :: ToJSON state
  => MisoString
  -- ^ The channel
  -> state
  -> action
  -- ^ Successful
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect parent props model action
track topic state = onChannel topic "track" (toJSON state)
-----------------------------------------------------------------------------
-- | Stop tracking this client's state.
untrack
  :: MisoString
  -- ^ The channel
  -> action
  -- ^ Successful
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect parent props model action
untrack topic successful errorful = withSink $ \sink ->
  callGlue "channel" (topic, "untrack" :: MisoString, [] :: [JSVal])
    >>= sink . either errorful (const successful)
-----------------------------------------------------------------------------
-- | Call a method of a subscribed channel, with one argument.
onChannel
  :: MisoString
  -> MisoString
  -> Value
  -> action
  -> (SupabaseError -> action)
  -> Effect parent props model action
onChannel topic name argument successful errorful = withSink $ \sink ->
  callGlue "channel" (topic, name, [argument])
    >>= sink . either errorful (const successful)
-----------------------------------------------------------------------------
-----------------------------------------------------------------------------
-- | The presence state of a channel a 'channelSub' subscribed to, now: the
-- states of the clients, by key.  @channel.presenceState()@
presenceState
  :: MisoString
  -- ^ The channel
  -> (Map MisoString [Value] -> action)
  -- ^ Successful
  -> (SupabaseError -> action)
  -- ^ Errorful (no such channel)
  -> Effect parent props model action
presenceState topic successful errorful = withSink $ \sink ->
  callGlue "presenceState" [topic] >>= \case
    Left err -> sink (errorful err)
    Right answer -> do
      state <- fromJSValUnchecked (answerData answer)
      sink (successful (presences state))
-----------------------------------------------------------------------------
-- | The names of the client's channels (an 'httpSend' with no 'channelSub'
-- of its channel makes one for the send: not those).
-- @supabase.getChannels()@
getChannels
  :: ([MisoString] -> action)
  -- ^ Successful
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect parent props model action
getChannels successful errorful = withSink $ \sink ->
  callGlue "channels" () >>= \case
    Left err -> sink (errorful err)
    Right answer -> decodeJSVal (answerData answer) >>= sink . either errorful successful
-----------------------------------------------------------------------------
-- | Remove all the client's channels: a 'channelSub' hears 'ChannelClosed'.
-- @supabase.removeAllChannels()@
removeAllChannels
  :: action
  -- ^ Successful
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect parent props model action
removeAllChannels = callSupabase_ [ method "removeAllChannels" () ]
-----------------------------------------------------------------------------
-- | The token Realtime authorizes the channels with (for private
-- channels): a JWT, or the session's ('Nothing').  supabase-js sets it as
-- the user signs in and out.  @supabase.realtime.setAuth(token)@
setAuth
  :: Maybe MisoString
  -> action
  -- ^ Successful
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect parent props model action
setAuth token = callSupabase_ [ Get "realtime", maybe (method "setAuth" ()) (\t -> method "setAuth" [t]) token ]
-----------------------------------------------------------------------------
