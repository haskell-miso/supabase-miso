-----------------------------------------------------------------------------
{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
-----------------------------------------------------------------------------
-- | The integration tests: they run supabase-miso against a local Supabase
-- (supabase start, in tests/), one after the other, and show each result in
-- the page, where run.mjs reads them.
--
-- A test is a name and an effect, which reports its result once with the
-- function it is given (a 'Check': Right with a detail when it passes, Left
-- with the reason when it fails).  A test of several calls goes from one to
-- the next with 'Then' (an effect) or 'ThenIO' (an action made in IO).
-----------------------------------------------------------------------------
module Main where
-----------------------------------------------------------------------------
import           Control.Concurrent (threadDelay)
import           Control.Monad (when)
import           Data.Char (isHexDigit)
import           Data.Function ((&))
import           Data.IORef (atomicModifyIORef', newIORef)
import           Data.List (isInfixOf, isPrefixOf, isSubsequenceOf, tails)
import qualified Data.Map.Strict as M
import           Data.Maybe (isJust, isNothing)
import           Miso hiding (Object (..))
import qualified Miso.Html.Element as H
import qualified Miso.DSL as DSL
import qualified Miso.Html.Property as P
import           Miso.JSON
import           Miso.String (MisoString, fromMisoString, ms)
-----------------------------------------------------------------------------
import           Supabase.Miso.Auth
import           Supabase.Miso.Core
import qualified Supabase.Miso.Database as DB
import           Supabase.Miso.Edge
import           Supabase.Miso.Realtime
import           Supabase.Miso.Storage
-----------------------------------------------------------------------------
main :: IO ()
main = startApp defaultEvents app
-----------------------------------------------------------------------------
app :: App Model Action
app = (component (Model [] 0 False "" []) update_ view_)
  { mount = Just Load
  , subs = [ authStateSub (\event _ -> AuthChanged event) (AuthChanged . UnknownAuthEvent . ("error: " <>) . errMessage) ]
  }
-----------------------------------------------------------------------------
type Eff = Effect () () Model Action
-----------------------------------------------------------------------------
type Check = Either MisoString MisoString
-----------------------------------------------------------------------------
type Test = (MisoString, (Check -> Action) -> Eff)
-----------------------------------------------------------------------------
data Outcome = Outcome MisoString Bool MisoString
  deriving (Eq)
-----------------------------------------------------------------------------
data Model
  = Model
  { outcomes :: [Outcome]
  , current  :: Int
  , finished :: Bool
  , runId    :: MisoString
  , authEvents :: [AuthChangeEvent]
  -- ^ What authStateSub saw
  } deriving (Eq)
-----------------------------------------------------------------------------
data Action
  = Load
  | Begin MisoString
  | Then Eff
  | ThenIO (IO Action)
  | Done Int Check
  | AuthChanged AuthChangeEvent
  | Ignore
-----------------------------------------------------------------------------
update_ :: Action -> Eff
update_ = \case
  Load ->
    io (Begin <$> (fromJSValUnchecked =<< jsg "testRun"))
  Begin rid -> do
    modify (\m -> m { runId = rid })
    start 0 rid
  Then eff -> eff
  ThenIO action -> io action
  Done i check -> do
    m <- get
    -- a test reports once: a listener that calls again is not heard
    when (i == current m) $ do
      let name = maybe "" fst (lookupTest i (runId m))
          outcome = either (Outcome name False) (Outcome name True) check
      put m { outcomes = outcomes m ++ [outcome], current = i + 1 }
      start (i + 1) (runId m)
  AuthChanged event ->
    modify (\m -> m { authEvents = authEvents m ++ [event] })
  Ignore -> pure ()
-----------------------------------------------------------------------------
start :: Int -> MisoString -> Eff
start i rid =
  case lookupTest i rid of
    Nothing -> modify (\m -> m { finished = True })
    Just (_, test) -> test (Done i)
-----------------------------------------------------------------------------
lookupTest :: Int -> MisoString -> Maybe Test
lookupTest i rid = case drop i (tests rid) of
  t : _ -> Just t
  [] -> Nothing
-----------------------------------------------------------------------------
view_ :: Model -> View () () Model Action
view_ m = H.div_ []
  [ H.h1_ [] [ "supabase-miso tests" ]
  , H.ul_ [] (map row (outcomes m))
  , if finished m
      then H.p_ [ P.data_ "done" "true" ] [ "done" ]
      else H.p_ [] [ text ("running: " <> maybe "" fst (lookupTest (current m) (runId m))) ]
  ]
  where
    row (Outcome name passed detail) =
      H.li_ [ P.data_ "test" name, P.data_ "status" (if passed then "pass" else "fail") ]
        [ text (name <> ": " <> detail) ]
-----------------------------------------------------------------------------
-- | Pass with the detail when the condition holds, else fail with it.
expect :: Bool -> MisoString -> Check
expect True detail = Right detail
expect False detail = Left detail
-----------------------------------------------------------------------------
failWith :: SupabaseError -> Check
failWith = Left . showError
-----------------------------------------------------------------------------
showError :: SupabaseError -> MisoString
showError = encode
-----------------------------------------------------------------------------
-- | A row of the todos table.
data Todo
  = Todo
  { todoId   :: Int
  , todoTask :: MisoString
  , todoDone :: Bool
  } deriving (Eq, Show)
-----------------------------------------------------------------------------
instance FromJSON Todo where
  parseJSON = withObject "Todo" $ \o ->
    Todo <$> o .: "id" <*> o .: "task" <*> o .: "is_complete"
-----------------------------------------------------------------------------
-- | The token hash of the newest magic link sent to the email, from the
-- local Supabase's Mailpit (which run.mjs serves at /mailpit).
magicLinkTokenHash :: MisoString -> IO (Either MisoString MisoString)
magicLinkTokenHash to = go (20 :: Int)
  where
    go 0 = pure (Left ("no magic link was sent to " <> to))
    go n = do
      found <- fetchJSON ("/mailpit/api/v1/search?query=to:" <> to)
      case field "messages" found of
        Success (Array (message : _)) ->
          case field "ID" message of
            Success (String messageId) -> do
              body <- fetchJSON ("/mailpit/api/v1/message/" <> messageId)
              pure $ case field "Text" body of
                Success (String text_) ->
                  maybe (Left text_) (Right . ms) (tokenHash (fromMisoString text_))
                _ -> Left (encode body)
            _ -> pure (Left (encode message))
        _ -> do
          threadDelay 250000
          go (n - 1)
    tokenHash text_ =
      case [ drop 6 t | t <- tails text_, "token=" `isPrefixOf` t ] of
        t : _ -> Just (takeWhile isHexDigit t)
        [] -> Nothing
-----------------------------------------------------------------------------
fetchJSON :: MisoString -> IO Value
fetchJSON url = do
  window <- jsg "window"
  response <- await =<< (window # "fetch" $ [url])
  fromJSValUnchecked =<< await =<< (response # "json" $ ())
-----------------------------------------------------------------------------
-- | Report, then stop the test's Sub.
finish :: MisoString -> Action -> Action
finish key report = Then $ do
  io (pure report)
  stopSub key
-----------------------------------------------------------------------------
-- | A field of an object.
field :: MisoString -> Value -> Result Value
field key = \case
  Object o -> maybe (Error ("no field " <> key)) Success (M.lookup key o)
  _ -> Error "not an object"
-----------------------------------------------------------------------------
tests :: MisoString -> [Test]
tests rid =
  [ ( "auth: a wrong password is invalid_credentials", \k ->
      signInWithPassword (SignInCredentials (Email ("nobody-" <> email)) (Password "not the password"))
        (\_ -> k (Left "signed in"))
        (\e -> k (expect (errCode e == Just "invalid_credentials" && errStatus e == Just 400) (showError e)))
    )
  , ( "auth: sign up with an email and a password", \k ->
      signUpEmail (SignUpEmail (Email email) password Nothing)
        (\d -> k (expect (isJust (adSession d) && userEmail (adUser d) == email) (userEmail (adUser d))))
        (k . failWith)
    )
  , ( "auth: sign out", \k ->
      signOut defaultSignOutOptions (k (Right "signed out")) (k . failWith)
    )
  , ( "auth: sign in with the password", \k ->
      signInWithPassword (SignInCredentials (Email email) (Password password))
        (\d -> k (expect (isJust (adSession d) && userEmail (adUser d) == email) (userEmail (adUser d))))
        (k . failWith)
    )
  , ( "auth: onAuthStateChange gives the session", \k ->
      -- unsubscribe once both the first event and the subscription came
      io $ do
        state <- newIORef (Nothing, False)
        -- twice: the second does nothing
        let both (Just subscription, True) = subUnsubscribe subscription >> subUnsubscribe subscription
            both _ = pure ()
            heard event session = ThenIO $ do
              both =<< atomicModifyIORef' state (\(s, _) -> ((s, True), (s, True)))
              pure (k (expect (event == InitialSession && isJust session) (ms (show event))))
            subscribed subscription = ThenIO $ do
              both =<< atomicModifyIORef' state (\(_, e) -> ((Just subscription, e), (Just subscription, e)))
              pure Ignore
        pure (Then (onAuthStateChange heard subscribed (k . failWith)))
    )
  , ( "errors: without the glue, a call is an error", \k ->
      withSink $ \sink -> do
        global <- DSL.Object <$> jsg "globalThis"
        glue <- jsg "supabaseMiso"
        setProp "supabaseMiso" jsNull global
        result <- runSteps [ Get "auth" ]
        setProp "supabaseMiso" glue global
        sink $ k $ case result of
          Left e -> expect ("supabase-miso: " `isPrefixOf` fromMisoString (errMessage e)) (showError e)
          Right _ -> Left "an answer without the glue"
    )
  , ( "database: insert a row, and answer it with its id", \k ->
      DB.runQuery (DB.from "todos" & DB.insert (object [ "task" .= milk ]) & DB.select "*" & DB.single)
        (\todo -> k (expect (todoTask todo == milk && not (todoDone todo) && todoId todo > 0) (ms (show todo))))
        (k . failWith)
    )
  , ( "database: insert rows", \k ->
      DB.runQuery_ (DB.from "todos" & DB.insert [ object [ "task" .= t ] | t <- [a, b, c, d] ])
        (k (Right "4 rows")) (k . failWith)
    )
  , ( "database: order and range", \k ->
      DB.runQuery (DB.from "todos" & DB.select "*" & DB.like "task" ("%-" <> rid) & DB.order "task" DB.Desc & DB.range 1 2)
        (\rows -> k (expect (map todoTask rows == [d, c]) (ms (show rows))))
        (k . failWith)
    )
  , ( "database: update with in_, and answer the rows", \k ->
      DB.runQuery (DB.from "todos" & DB.update (object [ "is_complete" .= True ]) & DB.in_ "task" [a, b] & DB.select "*" & DB.order "task" DB.Asc)
        (\rows -> k (expect (map todoTask rows == [a, b] && all todoDone rows) (ms (show rows))))
        (k . failWith)
    )
  , ( "database: runCount", \k ->
      DB.runCount (DB.from "todos" & DB.selectWith DB.defaultFetchOptions { DB.foCount = Just DB.Exact, DB.foHead = Just True } "*" & DB.like "task" ("%-" <> rid))
        (\n -> k (expect (n == 5) (ms (show n))))
        (k . failWith)
    )
  , ( "database: runQueryCount answers the rows and the count", \k ->
      DB.runQueryCount (DB.from "todos" & DB.selectWith DB.defaultFetchOptions { DB.foCount = Just DB.Exact } "*" & DB.eq "is_complete" True)
        (\rows n -> k (expect (length (rows :: [Todo]) == 2 && n == Just 2) (ms (show (length rows, n)))))
        (k . failWith)
    )
  , ( "database: runCount without a count is an error", \k ->
      DB.runCount (DB.from "todos" & DB.select "*")
        (\n -> k (Left (ms (show n))))
        (\e -> k (Right (errMessage e)))
    )
  , ( "database: rpc", \k ->
      DB.runQuery (DB.rpc "todos_count" (object [ "done" .= True ]))
        (\n -> k (expect (n == (2 :: Int)) (ms (show n))))
        (k . failWith)
    )
  , ( "database: or_ and not_", \k ->
      DB.runQuery (DB.from "todos" & DB.select "*" & DB.or_ ("task.eq." <> a <> ",task.eq." <> d) & DB.order "task" DB.Asc)
        (\rows -> Then $
          DB.runQuery (DB.from "todos" & DB.select "*" & DB.like "task" ("%-" <> rid) & DB.not_ "is_complete" "eq" True)
            (\rows' -> k (expect (map todoTask rows == [a, d] && length (rows' :: [Todo]) == 3) (ms (show (map todoTask rows, length rows')))))
            (k . failWith))
        (k . failWith)
    )
  , ( "database: maybeSingle answers Nothing for no row", \k ->
      DB.runQuery (DB.from "todos" & DB.select "*" & DB.eq "task" ("no such task" :: MisoString) & DB.maybeSingle)
        (\row -> k (expect (row == (Nothing :: Maybe Todo)) (ms (show row))))
        (k . failWith)
    )
  , ( "database: single with no row is PGRST116", \k ->
      DB.runQuery (DB.from "todos" & DB.select "*" & DB.eq "task" ("no such task" :: MisoString) & DB.single)
        (\row -> k (Left (ms (show (row :: Todo)))))
        (\e -> k (expect (errCode e == Just "PGRST116") (showError e)))
    )
  , ( "database: upsert by the primary key", \k ->
      DB.runQuery (DB.from "todos" & DB.select "*" & DB.eq "task" milk & DB.single)
        (\todo -> Then $
          DB.runQuery (DB.from "todos" & DB.upsert (object [ "id" .= todoId todo, "task" .= milk, "is_complete" .= True ]) & DB.select "*" & DB.single)
            (\todo' -> k (expect (todoId todo' == todoId todo && todoDone todo') (ms (show todo'))))
            (k . failWith))
        (k . failWith)
    )
  , ( "database: a check constraint is 23514", \k ->
      DB.runQuery_ (DB.from "todos" & DB.insert (object [ "task" .= ("" :: MisoString) ]))
        (k (Left "inserted an empty task"))
        (\e -> k (expect (errCode e == Just "23514" && errStatus e == Just 400) (showError e)))
    )
  , ( "database: row level security is 42501", \k ->
      DB.runQuery_ (DB.from "todos" & DB.insert (object [ "task" .= milk, "user_id" .= ("00000000-0000-0000-0000-000000000000" :: MisoString) ]))
        (k (Left "inserted a todo of another user"))
        (\e -> k (expect (errCode e == Just "42501" && "row-level security" `isInfixOf` fromMisoString (errMessage e)) (showError e)))
    )
  , ( "database: an answer that does not decode is an error", \k ->
      DB.runQuery (DB.from "todos" & DB.select "task")
        (\n -> k (Left (ms (show (n :: Int)))))
        (\e -> k (expect (errCode e == Nothing) (errMessage e)))
    )
  , ( "database: delete, and answer the rows", \k ->
      DB.runQuery (DB.from "todos" & DB.delete & DB.like "task" ("%-" <> rid) & DB.select "*")
        (\rows -> Then $
          DB.runCount (DB.from "todos" & DB.selectWith DB.defaultFetchOptions { DB.foCount = Just DB.Exact, DB.foHead = Just True } "*")
            (\n -> k (expect (length (rows :: [Todo]) == 5 && n == 0) (ms (show (length rows, n)))))
            (k . failWith))
        (k . failWith)
    )
  , ( "storage: upload, then download", \k ->
      io $ do
        file <- textFile "hello, storage" "hello.txt"
        pure $ Then $
          uploadFile "tests" path file (object [ "contentType" .= ("text/plain" :: MisoString) ])
            (\_ -> Then $
              downloadFile "tests" path Null
                (\blob -> ThenIO $ do
                  content <- blobText blob
                  pure (k (expect (content == "hello, storage") content)))
                (k . failWith))
            (k . failWith)
    )
  , ( "storage: list the folder", \k ->
      listAllFiles "tests" rid mempty
        (\files -> k (expect (map (field "name") files == [Success (String "hello.txt")]) (encode files)))
        (k . failWith)
    )
  , ( "storage: list with search options", \k ->
      io $ do
        file <- textFile "other" "other.txt"
        pure $ Then $
          uploadFile "tests" (rid <> "/other.txt") file Null
            (\_ -> Then $
              listAllFiles "tests" rid (listLimit 1 <> listOffset 0 <> listSortBy (sortColumn "name" <> sortOrder "desc"))
                (\files -> Then $
                  listAllFiles "tests" rid (listSearch "hello")
                    (\files' -> k (expect (map (field "name") files == [Success (String "other.txt")] && map (field "name") files' == [Success (String "hello.txt")]) (encode (files, files'))))
                    (k . failWith))
                (k . failWith))
            (k . failWith)
    )
  , ( "storage: a public URL", \k ->
      getPublicUrl "tests" path Null
        (\v -> k (expect (isUrl (field "publicUrl" v)) (encode v)))
        (k . failWith)
    )
  , ( "storage: a signed URL", \k ->
      createSignedUrl "tests" path 60
        (\v -> k (expect (isUrl (field "signedUrl" v)) (encode v)))
        (k . failWith)
    )
  , ( "storage: copy, move and remove", \k ->
      copyFile "tests" path (rid <> "/copy.txt") Null
        (\_ -> Then $
          moveFile "tests" (rid <> "/copy.txt") (rid <> "/moved.txt") Null
            (\_ -> Then $
              deleteFiles "tests" [ path, rid <> "/moved.txt", rid <> "/other.txt" ]
                (\_ -> Then $
                  listAllFiles "tests" rid mempty
                    (\files -> k (expect (null files) (encode files)))
                    (k . failWith))
                (k . failWith))
            (k . failWith))
        (k . failWith)
    )
  , ( "storage: a missing file is an error", \k ->
      downloadFile "tests" (rid <> "/missing.txt") Null
        (\_ -> k (Left "downloaded a missing file"))
        (\e -> k (expect (errStatus e == Just 400 || errStatus e == Just 404) (showError e)))
    )
  , ( "auth: getSession answers the session", \k ->
      getSession
        (\session -> k (expect (fmap (userEmail . sessionUser) session == Just email) (ms (show (fmap (userEmail . sessionUser) session)))))
        (k . failWith)
    )
  , ( "auth: getUser answers the user", \k ->
      getUser
        (\user -> k (expect (userEmail user == email && not (userIsAnonymous user)) (userEmail user)))
        (k . failWith)
    )
  , ( "auth: updateUser sets the user metadata", \k ->
      updateUser defaultUserAttributes { uaData = Just (object [ "name" .= ("Ada" :: MisoString) ]) }
        (\user -> k (expect (M.lookup "name" (userUserMetadata user) == Just (String "Ada")) (encode (userUserMetadata user))))
        (k . failWith)
    )
  , ( "auth: authStateSub saw the changes", \k -> do
      events <- authEvents <$> get
      let seen = ms (show events)
      io (pure (k (expect (take 1 events == [InitialSession] && [SignedOut, SignedIn, UserUpdated] `isSubsequenceOf` events) seen)))
    )
  , ( "auth: signInWithOAuth answers the provider's URL", \k ->
      signInWithOAuth "github" defaultOAuthOptions { oauthSkipBrowserRedirect = Just True, oauthScopes = Just "read:user" }
        (\url -> k (expect ("/authorize?provider=github" `isInfixOf` fromMisoString url) url))
        (k . failWith)
    )
  , ( "auth: a magic link, verified with its token hash", \k ->
      signInWithOtp (OtpEmail (Email email)) defaultOtpOptions { otpShouldCreateUser = Just False }
        (Then $ withSink $ \sink ->
          magicLinkTokenHash email >>= \case
            Left err -> sink (k (Left err))
            Right hash -> sink $ Then $
              verifyOtp (VerifyTokenHash hash EmailOtp)
                (\d -> k (expect (isJust (adSession d) && userEmail (adUser d) == email) (userEmail (adUser d))))
                (k . failWith))
        (k . failWith)
    )
  , ( "auth: resend", \k ->
      resend (ResendSignup (Email email)) defaultResendOptions (k (Right "sent")) (k . failWith)
    )
  , ( "auth: sign up with a phone and a password", \k ->
      signUpPhone (SignUpPhone (Phone phone) password Nothing)
        (\d -> k (expect (isJust (adSession d) && userPhone (adUser d) == phone) (userPhone (adUser d))))
        (k . failWith)
    )
  , ( "auth: sign in with a phone and a password", \k ->
      signOut defaultSignOutOptions
        (Then $ signInWithPhonePassword (PhoneCredentials (Phone phone) (Password password))
          (\d -> k (expect (isJust (adSession d) && userPhone (adUser d) == phone) (userPhone (adUser d))))
          (k . failWith))
        (k . failWith)
    )
  , ( "auth: a phone's one-time password", \k ->
      signInWithOtp (OtpPhone (Phone testPhone)) defaultOtpOptions
        (Then $ verifyOtp (VerifyPhone (Phone testPhone) "123456" SmsOtp)
          (\d -> k (expect (isJust (adSession d) && userPhone (adUser d) == testPhone) (userPhone (adUser d))))
          (k . failWith))
        (k . failWith)
    )
  , ( "auth: a wrong one-time password is otp_expired", \k ->
      verifyOtp (VerifyPhone (Phone testPhone) "000000" SmsOtp)
        (\_ -> k (Left "signed in"))
        (\e -> k (expect (errCode e == Just "otp_expired" && errStatus e == Just 403) (showError e)))
    )
  , ( "auth: sign in anonymously", \k ->
      signInAnonymously defaultAnonymousOptions
        (\d -> k (expect (isJust (adSession d) && userIsAnonymous (adUser d)) (ms (show (userIsAnonymous (adUser d))))))
        (k . failWith)
    )
  , ( "auth: signed out, getSession answers none and getUser an error", \k ->
      signOut defaultSignOutOptions
        (Then $ getSession
          (\session -> Then $ getUser
            (\user -> k (Left (userEmail user)))
            (\e -> k (expect (isNothing session) (errMessage e))))
          (k . failWith))
        (k . failWith)
    )
  , ( "realtime: sign in again", \k ->
      signInWithPassword (SignInCredentials (Email email) (Password password))
        (\_ -> k (Right email))
        (k . failWith)
    )
  , ( "realtime: postgres changes", \k ->
      startSub ("changes" :: MisoString) $
        channelSub ("todos-" <> rid) defaultChannelOptions
          [ OnPostgresChanges (postgresChanges "todos") { pgFilter = Just ("task=eq." <> live) } $ \change ->
              finish "changes" $ k $
                expect (changeEvent change == InsertEvent && field "task" (changeNew change) == Success (String live))
                  (encode (changeNew change))
            -- changes are heard once the server says so
          , OnSystem $ \message ->
              if field "extension" message == Success (String "postgres_changes")
                   && field "status" message == Success (String "ok")
                then Then $ DB.runQuery_ (DB.from "todos" & DB.insert (object [ "task" .= live ])) Ignore (k . failWith)
                else Ignore
          ]
          (\case
             ChannelSubscribed -> Ignore
             status -> k (Left (ms (show status))))
    )
  , ( "realtime: broadcast", \k ->
      startSub ("broadcast" :: MisoString) $
        channelSub room defaultChannelOptions { chBroadcastSelf = True }
          [ OnBroadcast "ping" $ \payload ->
              finish "broadcast" $ k (expect (field "n" payload == Success (Number 1)) (encode payload))
          ]
          (\case
             ChannelSubscribed -> Then $ sendBroadcast room "ping" (object [ "n" .= (1 :: Int) ]) Ignore (k . failWith)
             status -> k (Left (ms (show status))))
    )
  , ( "realtime: presence", \k ->
      startSub ("presence" :: MisoString) $
        channelSub lobby defaultChannelOptions { chPresenceKey = Just "ada" }
          [ OnPresenceSync $ \state ->
              case M.lookup "ada" state of
                Just (ada : _) | field "name" ada == Success (String "Ada") ->
                  finish "presence" $ k (Right (encode ada))
                _ -> Ignore
          ]
          (\case
             ChannelSubscribed -> Then $ track lobby (object [ "name" .= ("Ada" :: MisoString) ]) Ignore (k . failWith)
             status -> k (Left (ms (show status))))
    )
  , ( "realtime: sendBroadcast with no channelSub is an error", \k ->
      sendBroadcast ("nowhere-" <> rid) "ping" Null
        (k (Left "sent"))
        (\e -> k (expect ("no channel" `isInfixOf` fromMisoString (errMessage e)) (errMessage e)))
    )
  , ( "realtime: a second channelSub of the same name is an error", \k ->
      startSub ("dup1" :: MisoString) $
        channelSub "dup" defaultChannelOptions []
          (\case
             ChannelSubscribed -> Then $
               startSub ("dup2" :: MisoString) $
                 channelSub "dup" defaultChannelOptions []
                   (\status -> Then $ do
                      io $ pure $ k $ case status of
                        ChannelError e -> expect ("open already" `isInfixOf` fromMisoString e) e
                        _ -> Left (ms (show status))
                      stopSub ("dup2" :: MisoString)
                      stopSub ("dup1" :: MisoString))
             status -> finish "dup1" (k (Left (ms (show status)))))
    )
  , ( "realtime: a channelSub stopped and started again subscribes", \k ->
      startSub ("again1" :: MisoString) $
        channelSub "again" defaultChannelOptions []
          (\case
             ChannelSubscribed -> Then $ do
               stopSub ("again1" :: MisoString)
               startSub ("again2" :: MisoString) $
                 channelSub "again" defaultChannelOptions []
                   (\case
                      ChannelSubscribed -> finish "again2" (k (Right "subscribed again"))
                      status -> finish "again2" (k (Left (ms (show status)))))
             status -> finish "again1" (k (Left (ms (show status)))))
    )
  , ( "realtime: stopSub removes the channels", \k ->
      withSink $ \sink -> do
        let go :: Int -> IO ()
            go n = do
              client <- jsg "supabase"
              channels <- fromJSValUnchecked =<< (client # "getChannels" $ ()) ! "length"
              if channels == (0 :: Int) || n == 0
                then sink (k (expect (channels == 0) (ms (show channels) <> " channels")))
                else threadDelay 250000 >> go (n - 1)
        go 40
    )
  , ( "edge: invoke a function", \k ->
      invoke "hello" (object [ "name" .= ("miso" :: MisoString) ])
        (\v -> k (expect (field "message" v == Success (String "Hello, miso!")) (encode v)))
        (k . failWith)
    )
  , ( "edge: a string body is sent as JSON", \k ->
      invoke "hello" ("ada" :: MisoString)
        (\v -> k (expect (field "message" v == Success (String "Hello, ada!")) (encode v)))
        (k . failWith)
    )
  , ( "edge: a body with a content-type header (lower case) is JSON", \k ->
      invokeWith "hello" defaultInvokeOptions
        { ivBody = Just (object [ "name" .= ("grace" :: MisoString) ])
        , ivHeaders = [ ("content-type", "application/json") ]
        }
        (\v -> k (expect (field "message" v == Success (String "Hello, grace!")) (encode v)))
        (k . failWith)
    )
  , ( "edge: a function's error status, and what it answered", \k ->
      invoke "hello" (object [])
        (\v -> k (Left (encode (v :: Value))))
        (\e -> k (expect (errStatus e == Just 400 && maybe False (isInfixOf "no name" . fromMisoString) (errDetails e)) (showError e)))
    )
  ]
  where
    email = "test-" <> rid <> "@example.com"
    password = "a password for the tests"
    milk = "milk-" <> rid
    -- a new phone each run, and the test number of supabase/config.toml
    phone = "1555" <> ms (reverse (take 7 (reverse (fromMisoString rid :: String))))
    testPhone = "4152127777"
    live = "live-" <> rid
    room = "room-" <> rid
    lobby = "lobby-" <> rid
    [a, b, c, d] = [ t <> "-" <> rid | t <- ["a", "b", "c", "d"] ]
    path = rid <> "/hello.txt"
    isUrl = \case
      Success (String url) -> "http" `isPrefixOf` fromMisoString url
      _ -> False
-----------------------------------------------------------------------------
-- | A text file, as a page makes one: new File([content], name).
textFile :: MisoString -> MisoString -> IO File
textFile content name = do
  parts <- toJSVal [content]
  options <- toJSVal (object [ "type" .= ("text/plain" :: MisoString) ])
  fromJSValUnchecked =<< new (jsg "File") (parts, name, options)
-----------------------------------------------------------------------------
-- | The text of a Blob (or a File).
blobText :: File -> IO MisoString
blobText blob = fromJSValUnchecked =<< await =<< (blob # "text" $ ())
-----------------------------------------------------------------------------
