-----------------------------------------------------------------------------
{-# LANGUAGE CPP               #-}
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
import           Control.Exception (throwIO)
import           Control.Monad (when)
import           Data.Char (isAlphaNum, isSpace, toLower)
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
import qualified Supabase.Miso.Edge as Edge
import           Supabase.Miso.Realtime
import qualified Supabase.Miso.Realtime as Realtime
import           Supabase.Miso.Storage
-----------------------------------------------------------------------------
#ifdef WASM
foreign export javascript "hs_start" main :: IO ()
#endif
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
-- | The text of the newest email a search finds (@to:@ an address, and
-- @subject:@ a word), from the local Supabase's Mailpit (which run.mjs
-- serves at /mailpit).
newestEmail :: MisoString -> IO (Either MisoString MisoString)
newestEmail query = go (20 :: Int)
  where
    go 0 = pure (Left ("no email: " <> query))
    go n = do
      found <- fetchJSON . ("/mailpit/api/v1/search?query=" <>) =<< encodeURIComponent query
      case field "messages" found of
        Success (Array (message : _)) ->
          case field "ID" message of
            Success (String messageId) -> do
              body <- fetchJSON ("/mailpit/api/v1/message/" <> messageId)
              pure $ case field "Text" body of
                Success (String text_) -> Right text_
                _ -> Left (encode body)
            _ -> pure (Left (encode message))
        _ -> do
          threadDelay 250000
          go (n - 1)
-----------------------------------------------------------------------------
-- | The token hash of the newest magic link sent to the email (the PKCE
-- flow's begins @pkce_@).
magicLinkTokenHash :: MisoString -> IO (Either MisoString MisoString)
magicLinkTokenHash to = do
  sent <- newestEmail ("to:" <> to)
  pure $ sent >>= \text_ ->
    case [ drop 6 t | t <- tails (fromMisoString text_), "token=" `isPrefixOf` t ] of
      t : _ -> Right (ms (takeWhile (\c -> isAlphaNum c || c == '_') t))
      [] -> Left text_
-----------------------------------------------------------------------------
-- | The code an email's link brings back (the PKCE flow): run.mjs follows
-- the link, to where Supabase Auth redirects, @site?code=@.
linkCode :: MisoString -> IO (Either MisoString MisoString)
linkCode query = do
  sent <- newestEmail query
  case sent >>= verifyLink . fromMisoString of
    Left err -> pure (Left err)
    Right link -> do
      redirect <- fetchJSON . ("/redirect-of?url=" <>) =<< encodeURIComponent link
      pure $ case field "location" redirect of
        Success (String location)
          | c : _ <- [ takeWhile (`notElem` ("&#" :: String)) (drop 5 t) | t <- tails (fromMisoString location), "code=" `isPrefixOf` t ] -> Right (ms c)
        _ -> Left (encode redirect)
  where
    verifyLink text_ =
      case [ takeWhile linkChar t | t <- tails text_, "http" `isPrefixOf` t, "/auth/v1/verify" `isInfixOf` takeWhile linkChar t ] of
        l : _ -> Right (ms l)
        [] -> Left (ms text_)
    linkChar c = not (isSpace c) && c `notElem` (")]>\"" :: String)
-----------------------------------------------------------------------------
-- | An ID token, for the user (sub, email) from the tests' OpenID Connect
-- issuer (the oidc function), with the hash of the nonce, if any.
idToken :: MisoString -> MisoString -> Maybe MisoString -> (MisoString -> Action) -> (SupabaseError -> Action) -> Eff
idToken sub email_ nonce ok err =
  invoke "oidc" (object [ "sub" .= sub, "email" .= email_, "nonce" .= nonce ])
    (\v -> case field "id_token" v of
       Success (String token) -> ok token
       _ -> err (supabaseError (encode (v :: Value))))
    err
-----------------------------------------------------------------------------
encodeURIComponent :: MisoString -> IO MisoString
encodeURIComponent s_ = do
  global <- jsg "globalThis"
  fromJSValUnchecked =<< (global # "encodeURIComponent" $ [s_])
-----------------------------------------------------------------------------
fetchText :: MisoString -> IO MisoString
fetchText url = do
  window <- jsg "window"
  response <- await =<< (window # "fetch" $ [url])
  fromJSValUnchecked =<< await =<< (response # "text" $ ())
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
      signUpEmail (SignUpEmail (Email email) password (Just defaultSignUpEmailOptions { sueSignUpData = Just (object [ "plan" .= ("free" :: MisoString) ]) }))
        (\d -> k (expect (isJust (adSession d) && userEmail (adUser d) == email && M.lookup "plan" (userUserMetadata (adUser d)) == Just (String "free")) (encode (userUserMetadata (adUser d)))))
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
#ifdef WASM
  -- (GHC's WebAssembly backend has no js-sources: the library evaluates
  -- the glue when it is not there)
  , ( "errors: without the glue, a call evaluates it (GHC's WebAssembly backend)", \k ->
#else
  , ( "errors: without the glue, a call is an error", \k ->
#endif
      withSink $ \sink -> do
        global <- DSL.Object <$> jsg "globalThis"
        glue <- jsg "supabaseMiso"
        setProp "supabaseMiso" jsNull global
        result <- runSteps [ Get "auth" ]
        setProp "supabaseMiso" glue global
        sink $ k $ case result of
#ifdef WASM
          Left e -> failWith e
          Right _ -> Right "the glue, evaluated again"
#else
          Left e -> expect ("supabase-miso: " `isPrefixOf` fromMisoString (errMessage e)) (showError e)
          Right _ -> Left "an answer without the glue"
#endif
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
      signUpPhone (SignUpPhone (Phone phone) password (Just defaultSignUpPhoneOptions { supSignUpData = Just (object [ "plan" .= ("phone" :: MisoString) ]) }))
        (\d -> k (expect (isJust (adSession d) && userPhone (adUser d) == phone && M.lookup "plan" (userUserMetadata (adUser d)) == Just (String "phone")) (encode (userUserMetadata (adUser d)))))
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
  , ( "database: likeAllOf, likeAnyOf, ilikeAllOf, ilikeAnyOf", \k ->
      DB.runQuery (things (DB.likeAllOf "name" ["%an%", "%a"]))
        (\r1 -> Then $ DB.runQuery (things (DB.likeAnyOf "name" ["apple", "cherry"]))
          (\r2 -> Then $ DB.runQuery (things (DB.ilikeAllOf "name" ["%AN%", "%A"]))
            (\r3 -> Then $ DB.runQuery (things (DB.ilikeAnyOf "name" ["APPLE", "CHERRY"]))
              (\r4 ->
                let got = map names [r1, r2, r3, r4]
                in k (expect (got == [["banana"], ["apple", "cherry"], ["banana"], ["apple", "cherry"]]) (ms (show got))))
              (k . failWith))
            (k . failWith))
          (k . failWith))
        (k . failWith)
    )
  , ( "database: regexMatch and regexIMatch", \k ->
      DB.runQuery (things (DB.regexMatch "name" "^b"))
        (\r1 -> Then $ DB.runQuery (things (DB.regexIMatch "name" "^C"))
          (\r2 -> k (expect (names r1 == ["banana"] && names r2 == ["cherry"]) (ms (show (names r1, names r2)))))
          (k . failWith))
        (k . failWith)
    )
  , ( "database: isDistinct, which nulls are too", \k ->
      DB.runQuery (things (DB.isDistinct "note" ("yellow" :: MisoString)))
        (\r1 -> Then $ DB.runQuery (things (DB.neq "note" ("yellow" :: MisoString)))
          (\r2 -> k (expect (names r1 == ["apple", "cherry"] && null (names r2)) (ms (show (names r1, names r2)))))
          (k . failWith))
        (k . failWith)
    )
  , ( "database: the range filters", \k ->
      let q f = DB.runQuery (things f)
      in q (DB.rangeGt "span" "[2,8)") (\r1 -> Then $
         q (DB.rangeGte "span" "[2,8)") (\r2 -> Then $
         q (DB.rangeLt "span" "[5,8)") (\r3 -> Then $
         q (DB.rangeLte "span" "[2,8)") (\r4 -> Then $
         q (DB.rangeAdjacent "span" "[6,10)") (\r5 ->
           let got = map names [r1, r2, r3, r4, r5]
           in k (expect (got == [["cherry"], ["banana", "cherry"], ["apple"], ["apple", "banana"], ["banana", "cherry"]]) (ms (show got))))
         (k . failWith)) (k . failWith)) (k . failWith)) (k . failWith)) (k . failWith)
    )
  , ( "database: orderWith, nulls first", \k ->
      DB.runQuery (DB.from "things" & DB.select "*" & DB.orderWith DB.defaultOrderOptions { DB.ooNullsFirst = Just True } "note" & DB.order "id" DB.Asc)
        (\r -> k (expect (names r == ["apple", "cherry", "banana"]) (ms (show (names r)))))
        (k . failWith)
    )
  , ( "database: neq, gt, gte, lt and lte", \k ->
      let q f = DB.runQuery (things f)
      in q (DB.neq "id" (2 :: Int)) (\r1 -> Then $
         q (DB.gt "id" (1 :: Int)) (\r2 -> Then $
         q (DB.gte "id" (2 :: Int)) (\r3 -> Then $
         q (DB.lt "id" (2 :: Int)) (\r4 -> Then $
         q (DB.lte "id" (2 :: Int)) (\r5 ->
           let got = map names [r1, r2, r3, r4, r5]
           in k (expect (got == [["apple", "cherry"], ["banana", "cherry"], ["banana", "cherry"], ["apple"], ["apple", "banana"]]) (ms (show got))))
         (k . failWith)) (k . failWith)) (k . failWith)) (k . failWith)) (k . failWith)
    )
  , ( "database: ilike, notIn, match and filter_", \k ->
      let q f = DB.runQuery (things f)
      in q (DB.ilike "name" "%AN%") (\r1 -> Then $
         q (DB.notIn "id" [1, 3 :: Int]) (\r2 -> Then $
         q (DB.match (object [ "name" .= ("apple" :: MisoString), "id" .= (1 :: Int) ])) (\r3 -> Then $
         q (DB.filter_ "name" "in" ("(apple,cherry)" :: MisoString)) (\r4 ->
           let got = map names [r1, r2, r3, r4]
           in k (expect (got == [["banana"], ["banana"], ["apple"], ["apple", "cherry"]]) (ms (show got))))
         (k . failWith)) (k . failWith)) (k . failWith)) (k . failWith)
    )
  , ( "database: contains, containedBy and overlaps, of a range", \k ->
      let q f = DB.runQuery (things f)
      in q (DB.contains "span" ("[4,5)" :: MisoString)) (\r1 -> Then $
         q (DB.containedBy "span" ("[0,7)" :: MisoString)) (\r2 -> Then $
         q (DB.overlaps "span" ("[5,11)" :: MisoString)) (\r3 ->
           let got = map names [r1, r2, r3]
           in k (expect (got == [["banana"], ["apple", "banana"], ["banana", "cherry"]]) (ms (show got))))
         (k . failWith)) (k . failWith)) (k . failWith)
    )
  , ( "database: textSearch", \k ->
      DB.runQuery (things (DB.textSearch "name" "cherries"))
        (\r -> k (expect (names r == ["cherry"]) (ms (show (names r)))))
        (k . failWith)
    )
  , ( "database: limit", \k ->
      DB.runQuery (things (DB.limit 2))
        (\r -> k (expect (names r == ["apple", "banana"]) (ms (show (names r)))))
        (k . failWith)
    )
  , ( "database: rpcWith, with GET", \k ->
      DB.runQuery (DB.rpcWith DB.defaultRpcOptions { DB.roGet = Just True } "request_method" (object []))
        (\m1 -> Then $ DB.runQuery (DB.rpc "request_method" (object []))
          (\m2 -> k (expect ((m1, m2) == ("GET" :: MisoString, "POST" :: MisoString)) (ms (show (m1, m2)))))
          (k . failWith))
        (k . failWith)
    )
  , ( "database: insertWith, with a count and the columns' defaults", \k ->
      DB.runQueryCount (DB.from "todos" & DB.insertWith DB.defaultInsertOptions { DB.ioCount = Just DB.Exact, DB.ioDefaultToNull = Just False } [ object [ "task" .= w1 ], object [ "task" .= w2, "is_complete" .= True ] ] & DB.select "*")
        (\todos n -> k (expect (n == Just 2 && map todoDone todos == [False, True]) (ms (show (todos, n)))))
        (k . failWith)
    )
  , ( "database: upsertWith, ignoring duplicates", \k ->
      DB.runQuery (DB.from "todos" & DB.insert (object [ "task" .= u1 ]) & DB.select "*" & DB.single)
        (\todo -> Then $
          DB.runQuery (DB.from "todos" & DB.upsertWith DB.defaultUpsertOptions { DB.upOnConflict = Just "id", DB.upIgnoreDuplicates = Just True } (object [ "id" .= todoId todo, "task" .= ("changed" :: MisoString) ]) & DB.select "*")
            (\rows -> Then $ DB.runQuery (DB.from "todos" & DB.select "*" & DB.eq "id" (todoId todo) & DB.single)
              (\after -> k (expect (todoTask after == u1 && null (rows :: [Todo])) (ms (show (rows, after)))))
              (k . failWith))
            (k . failWith))
        (k . failWith)
    )
  , ( "database: updateWith and deleteWith, with counts", \k ->
      DB.runQueryCount (DB.from "todos" & DB.updateWith DB.defaultUpdateOptions { DB.uoCount = Just DB.Exact } (object [ "is_complete" .= True ]) & DB.in_ "task" [w1, w2] & DB.select "*")
        (\updated n1 -> Then $
          DB.runQueryCount (DB.from "todos" & DB.deleteWith DB.defaultDeleteOptions { DB.doCount = Just DB.Exact } & DB.in_ "task" [w1, w2, u1] & DB.select "*")
            (\deleted n2 -> k (expect (n1 == Just 2 && n2 == Just 3 && all todoDone (updated :: [Todo]) && length (deleted :: [Todo]) == 3) (ms (show (n1, n2)))))
            (k . failWith))
        (k . failWith)
    )
  , ( "core: callSupabase, callSupabase_ and callSupabaseWith, for any call", \k ->
      callSupabase [ method "from" ["things" :: MisoString], method "select" ["name" :: MisoString], method "eq" ("id" :: MisoString, 1 :: Int), method "single" () ]
        (\v -> Then $ callSupabase_ [ method "from" ["things" :: MisoString], method "select" ["name" :: MisoString] ]
          (Then $ callSupabaseWith [ method "from" ["things" :: MisoString], method "select" ("*" :: MisoString, object [ "count" .= ("exact" :: MisoString), "head" .= True ]) ]
            (\answer -> pure (Right (k (expect (field "name" v == Success (String "apple") && answerCount answer == Just 3) (encode v)))))
            (k . failWith))
          (k . failWith))
        (k . failWith)
    )
  , ( "core: runSteps, runStepsNow, callGlue and decodeJSVal, in IO", \k ->
      withSink $ \sink -> do
        r1 <- runSteps [ method "from" ["things" :: MisoString], method "select" ["name" :: MisoString], method "order" ["id" :: MisoString] ]
        rows <- either (pure . Left) (decodeJSVal . answerData) r1
        r2 <- runStepsNow [ Get "storage", method "from" ["tests" :: MisoString], method "getPublicUrl" ["a.txt" :: MisoString] ]
        url <- either (pure . Left) (decodeJSVal . answerData) r2
        r3 <- callGlue "channels" ()
        channels <- either (pure . Left) (decodeJSVal . answerData) r3
        sink $ k $ case (rows, url, channels) of
          (Right rs, Right u, Right _) -> expect (names rs == ["apple", "banana", "cherry"] && isUrl (field "publicUrl" u)) (encode u)
          _ -> Left (ms (show (either errMessage (const "") rows, either errMessage encode url, either errMessage (const "") (channels :: Either SupabaseError [MisoString]))))
    )
  , ( "core: withGlue, readAnswer, trySupabase and supabaseError", \k ->
      withSink $ \sink -> do
        viaGlue <- withGlue $ \glue -> readAnswer =<< (glue # "channels" $ ())
        failed <- toJSVal (object [ "ok" .= False, "error" .= object [ "message" .= ("no" :: MisoString), "code" .= ("a_code" :: MisoString), "status" .= (418 :: Int) ] ])
        answer <- readAnswer failed
        thrown <- trySupabase (throwIO (userError "thrown") :: IO (Either SupabaseError ()))
        sink $ k $ case (viaGlue, answer, thrown) of
          (Right _, Left e1, Left e2) ->
            expect (errCode e1 == Just "a_code" && errStatus e1 == Just 418 && "supabase-miso: " `isPrefixOf` fromMisoString (errMessage e2) && "thrown" `isInfixOf` fromMisoString (errMessage e2) && errMessage (supabaseError "mine") == "mine") (showError e2)
          _ -> Left (ms (show (either errMessage (const "an answer") viaGlue, either errMessage (const "an answer") answer, either errMessage (const "an answer") thrown)))
    )
  , ( "database: limitIn and rangeIn, of a referenced table", \k ->
      DB.runQuery (DB.from "things" & DB.select "name, thing_tags(tag)" & DB.eq "id" (1 :: Int) & DB.limitIn "thing_tags" 1 & DB.single)
        (\v1 -> Then $ DB.runQuery (DB.from "things" & DB.select "name, thing_tags(tag)" & DB.eq "id" (1 :: Int) & DB.rangeIn "thing_tags" 1 1 & DB.single)
          (\v2 -> k (expect (map (fmap length . tags) [v1, v2] == [Just 1, Just 1] && tags v1 /= tags v2) (encode [v1, v2])))
          (k . failWith))
        (k . failWith)
    )
  , ( "database: schema", \k ->
      DB.runQuery (DB.from "notes" & DB.schema "extra" & DB.select "body" & DB.single)
        (\v -> k (expect (field "body" v == Success (String "in another schema")) (encode v)))
        (k . failWith)
    )
  , ( "database: getOpenApiSpec", \k ->
      DB.getOpenApiSpec
        (\v -> k $ case field "paths" v of
            Success (Object paths) -> expect (M.member "/things" paths) (ms (show (M.keys paths)))
            other -> Left (ms (show other)))
        (k . failWith)
    )
  , ( "database: csv", \k ->
      DB.runQuery (DB.from "things" & DB.select "id,name" & DB.order "id" DB.Asc & DB.csv)
        (\t -> k (expect (t == ("id,name\n1,apple\n2,banana\n3,cherry" :: MisoString)) t))
        (k . failWith)
    )
  , ( "database: geojson", \k ->
      DB.runQuery (DB.from "places" & DB.select "name, location" & DB.geojson)
        (\v -> k (expect (field "type" v == Success (String "FeatureCollection")) (encode v)))
        (k . failWith)
    )
  , ( "database: explain", \k ->
      DB.runQuery (DB.from "things" & DB.select "*" & DB.explain DB.defaultExplainOptions)
        (\plan -> k (expect ("Scan" `isInfixOf` fromMisoString plan) plan))
        (k . failWith)
    )
  , ( "database: stripNulls", \k ->
      DB.runQuery (DB.from "things" & DB.select "id, note" & DB.order "id" DB.Asc & DB.stripNulls)
        (\rows -> k (expect (map (has . field "note") rows == [False, True, False]) (encode rows)))
        (k . failWith)
    )
  , ( "database: retry", \k ->
      DB.runQuery (DB.from "things" & DB.select "*" & DB.retry False)
        (\rows -> k (expect (length (rows :: [Value]) == 3) (encode rows)))
        (k . failWith)
    )
  , ( "database: setHeader", \k ->
      DB.runQuery (DB.rpc "request_header" (object [ "name" .= ("x-test" :: MisoString) ]) & DB.setHeader "x-test" "hello")
        (\v -> k (expect (v == ("hello" :: MisoString)) v))
        (k . failWith)
    )
  , ( "database: rollback keeps no change", \k ->
      DB.runQuery (DB.from "todos" & DB.insert (object [ "task" .= rolled ]) & DB.select "*" & DB.single & DB.rollback)
        (\todo -> Then $
          DB.runCount (DB.from "todos" & DB.selectWith DB.defaultFetchOptions { DB.foCount = Just DB.Exact, DB.foHead = Just True } "*" & DB.eq "task" rolled)
            (\n -> k (expect (todoTask todo == rolled && n == 0) (ms (show (todo, n)))))
            (k . failWith))
        (k . failWith)
    )
  , ( "database: maxAffected", \k ->
      DB.runQuery_ (DB.from "todos" & DB.insert [ object [ "task" .= t ] | t <- [m1, m2] ])
        (Then $ DB.runQuery_ (DB.from "todos" & DB.update (object [ "is_complete" .= True ]) & DB.in_ "task" [m1, m2] & DB.maxAffected 1)
          (k (Left "updated 2 rows"))
          (\e -> k (expect (errCode e == Just "PGRST124") (showError e))))
        (k . failWith)
    )
  , ( "database: abortSignal, after a time", \k ->
      DB.runQuery (DB.rpc "slow" (object []) & DB.abortSignal (DB.timeoutSignal 200))
        (\n -> k (Left (ms (show (n :: Int)))))
        (\e -> k (expect (mentions ["abort", "timed out", "timeout"] (errMessage e)) (showError e)))
    )
  , ( "database: abortSignal, with a controller", \k ->
      io $ do
        controller <- DB.newAbortController
        DB.abort controller
        pure $ Then $
          DB.runQuery (DB.from "things" & DB.select "*" & DB.abortSignal (DB.controllerSignal controller))
            (\rows -> k (Left (encode (rows :: [Value]))))
            (\e -> k (expect (mentions ["abort"] (errMessage e)) (showError e)))
    )
  , ( "edge: setAuth sends the token", \k ->
      invokeWith "headers" (Edge.setAuth "a-token" defaultInvokeOptions)
        (\v -> k (expect (field "authorization" v == Success (String "Bearer a-token")) (encode v)))
        (k . failWith)
    )
  , ( "realtime: httpSend, to a channelSub", \k ->
      startSub ("rest" :: MisoString) $
        channelSub rest defaultChannelOptions
          [ OnBroadcast "posted" $ \payload ->
              finish "rest" $ k (expect (field "n" payload == Success (Number 2)) (encode payload))
          ]
          (\case
             ChannelSubscribed -> Then $ httpSend rest "posted" (object [ "n" .= (2 :: Int) ]) defaultHttpSendOptions Ignore (k . failWith)
             status -> k (Left (ms (show status))))
    )
  , ( "realtime: httpSend, with no channelSub, leaves no channel", \k ->
      httpSend nobody "posted" (object []) defaultHttpSendOptions
        (Then $ getChannels
          (\channels -> k (expect (nobody `notElem` channels) (ms (show channels))))
          (k . failWith))
        (k . failWith)
    )
  , ( "realtime: presenceState and getChannels", \k ->
      startSub ("state" :: MisoString) $
        channelSub hall defaultChannelOptions { chPresenceKey = Just "grace" }
          [ OnPresenceSync $ \state ->
              if M.member "grace" state
                then Then $ presenceState hall
                  (\now -> Then $ getChannels
                    (\channels -> finish "state" $ k (expect (M.member "grace" now && hall `elem` channels) (ms (show (M.keys now, channels)))))
                    (k . failWith))
                  (k . failWith)
                else Ignore
          ]
          (\case
             ChannelSubscribed -> Then $ track hall (object [ "name" .= ("Grace" :: MisoString) ]) Ignore (k . failWith)
             status -> k (Left (ms (show status))))
    )
  , ( "realtime: untrack", \k ->
      startSub ("leave" :: MisoString) $
        channelSub leaving defaultChannelOptions { chPresenceKey = Just "lin" }
          [ OnPresenceJoin $ \key _ -> if key == "lin" then Then (untrack leaving Ignore (k . failWith)) else Ignore
          , OnPresenceLeave $ \key _ -> if key == "lin" then finish "leave" (k (Right "left")) else Ignore
          ]
          (\case
             ChannelSubscribed -> Then $ track leaving (object [ "name" .= ("Lin" :: MisoString) ]) Ignore (k . failWith)
             status -> k (Left (ms (show status))))
    )
  , ( "realtime: presenceState with no channelSub is an error", \k ->
      presenceState nobody
        (\state -> k (Left (ms (show (M.keys state)))))
        (\e -> k (expect ("no channel" `isInfixOf` fromMisoString (errMessage e)) (errMessage e)))
    )
  , ( "realtime: setAuth", \k ->
      Realtime.setAuth Nothing (k (Right "set")) (k . failWith)
    )
  , ( "realtime: removeAllChannels closes a channelSub's channel", \k ->
      startSub ("doomed" :: MisoString) $
        channelSub doomed defaultChannelOptions []
          (\case
             ChannelSubscribed -> Then $ removeAllChannels Ignore (k . failWith)
             ChannelClosed -> Then $ getChannels
               (\channels -> finish "doomed" $ k (expect (null channels) (ms (show channels))))
               (k . failWith)
             status -> finish "doomed" (k (Left (ms (show status)))))
    )
  , ( "storage: fileExists (and of a missing bucket), fileInfo and listFilesV2", \k ->
      io $ do
        file <- textFile "some info" "info.txt"
        pure $ Then $
          uploadFile "tests" info file (object [ "contentType" .= ("text/plain" :: MisoString) ])
            (\_ -> Then $ fileExists "tests" info
              (\yes -> Then $ fileExists "tests" (rid <> "/missing.txt")
                (\no -> Then $ fileExists ("missing-" <> rid) "a.txt"
                  (\_ -> k (Left "a missing bucket: no error"))
                  (\nobucket -> Then $ fileInfo "tests" info Null
                    (\i -> Then $ listFilesV2 "tests" (object [ "prefix" .= (rid <> "/") ])
                      (\l -> k (expect (yes && not no && errCode nobucket == Just "NoSuchBucket" && field "size" i == Success (Number 9) && "info.txt" `isInfixOf` fromMisoString (encode l)) (encode [i, l])))
                      (k . failWith))
                    (k . failWith)))
                (k . failWith))
              (k . failWith))
            (k . failWith)
    )
  , ( "storage: replaceFile, createSignedUrls", \k ->
      io $ do
        file <- textFile "replaced" "info.txt"
        pure $ Then $
          replaceFile "tests" info file (object [ "contentType" .= ("text/plain" :: MisoString) ])
            (\_ -> Then $ createSignedUrls "tests" [info, rid <> "/missing.txt"] 60
              (\urls -> case urls of
                 Array [found, missing] | Success (String url) <- field "signedUrl" found -> ThenIO $ do
                   content <- fetchText url
                   pure (k (expect (content == "replaced" && field "error" missing /= Success Null) (encode urls)))
                 _ -> k (Left (encode urls)))
              (k . failWith))
            (k . failWith)
    )
  , ( "storage: createSignedUploadUrl, then uploadToSignedUrl", \k ->
      createSignedUploadUrl "tests" signed Null
        (\v -> case field "token" v of
           Success (String token) -> ThenIO $ do
             file <- textFile "with a token" "signed.txt"
             pure $ Then $ uploadToSignedUrl "tests" signed token file (object [ "contentType" .= ("text/plain" :: MisoString) ])
               (\_ -> Then $ downloadFile "tests" signed Null
                 (\blob -> ThenIO $ do
                   content <- blobText blob
                   pure (k (expect (content == "with a token") content)))
                 (k . failWith))
               (k . failWith)
           _ -> k (Left (encode v)))
        (k . failWith)
    )
  , ( "storage: createBucket, getBucket and listBuckets", \k ->
      createBucket made (BucketOptions False ["text/plain"] 1024)
        (\_ -> Then $ getBucket made
          (\b -> Then $ listBuckets
            (\bs -> k (expect (field "public" b == Success (Bool False) && field "file_size_limit" b == Success (Number 1024) && field "allowed_mime_types" b == Success (toJSON ["text/plain" :: MisoString]) && made `elem` names bs) (encode [b, toJSON bs])))
            (k . failWith))
          (k . failWith))
        (k . failWith)
    )
  , ( "storage: updateBucket", \k ->
      updateBucket made (BucketOptions True ["text/plain", "image/png"] 2048)
        (\_ -> Then $ getBucket made
          (\b -> k (expect (field "public" b == Success (Bool True) && field "file_size_limit" b == Success (Number 2048)) (encode b)))
          (k . failWith))
        (k . failWith)
    )
  , ( "storage: deleteBucket, once deleteFiles emptied it", \k ->
      io $ do
        file <- textFile "in a bucket" "a.txt"
        pure $ Then $
          uploadFile made "a.txt" file (object [ "contentType" .= ("text/plain" :: MisoString) ])
            (\_ -> Then $ deleteFiles made ["a.txt"]
              (\_ -> Then $ listAllFiles made "" mempty
                (\files -> Then $ deleteBucket made
                  (\_ -> Then $ listBuckets
                    (\bs -> k (expect (null files && made `notElem` names bs) (encode [toJSON files, toJSON bs])))
                    (k . failWith))
                  (k . failWith))
                (k . failWith))
              (k . failWith))
            (k . failWith)
    )
  , ( "auth: getClaims", \k ->
      getClaims
        (\claims -> k (expect (fmap (field "email") claims == Just (Success (String email))) (encode claims)))
        (k . failWith)
    )
  , ( "auth: refreshSession", \k ->
      getSession
        (\before -> Then $ refreshSession Nothing
          (\d -> k (expect (isJust (adSession d) && fmap sessionRefreshToken (adSession d) /= fmap sessionRefreshToken before) (userEmail (adUser d))))
          (k . failWith))
        (k . failWith)
    )
  , ( "auth: setSession", \k ->
      getSession
        (\case
           Nothing -> k (Left "no session")
           Just session -> Then $ setSession (sessionAccessToken session) (sessionRefreshToken session)
             (\d -> k (expect (isJust (adSession d) && userEmail (adUser d) == email) (userEmail (adUser d))))
             (k . failWith))
        (k . failWith)
    )
  , ( "auth: getUserIdentities", \k ->
      getUserIdentities
        (\identities -> k (expect (map identityProvider identities == ["email"]) (ms (show (map identityProvider identities)))))
        (k . failWith)
    )
  , ( "auth: linkIdentity answers the provider's URL", \k ->
      linkIdentity "github" defaultOAuthOptions { oauthSkipBrowserRedirect = Just True }
        (\url -> k (expect ("github.com" `isInfixOf` fromMisoString url) url))
        (k . failWith)
    )
  , ( "auth: unlinkIdentity of the only identity is an error", \k ->
      getUserIdentities
        (\case
           [identity] -> Then $ unlinkIdentity identity
             (k (Left "unlinked the only identity"))
             (\e -> k (expect (errCode e == Just "single_identity_not_deletable") (showError e)))
           identities -> k (Left (ms (show (length identities)))))
        (k . failWith)
    )
  , ( "auth: reauthenticate sends a code", \k ->
      reauthenticate
        (Then $ withSink $ \sink -> do
          sent <- newestEmail ("to:" <> email <> " subject:verification")
          sink (k (either Left (\text_ -> expect (any (\w -> length w == 6 && all (`elem` ['0' .. '9']) w) (words (fromMisoString text_))) text_) sent)))
        (k . failWith)
    )
  , ( "auth: linkIdentityWithIdToken, then unlinkIdentity", \k ->
      idToken ("linked-" <> rid) ("linked-" <> email) Nothing
        (\token -> Then $ linkIdentityWithIdToken (idTokenCredentials "keycloak" token)
          (\d -> Then $ getUserIdentities
            (\identities -> case [ i | i <- identities, identityProvider i == "keycloak" ] of
               [linked] -> Then $ unlinkIdentity linked
                 (Then $ getUserIdentities
                   (\after -> k (expect (userEmail (adUser d) == email && length identities == 2 && map identityProvider after == ["email"]) (ms (show (map identityProvider identities, map identityProvider after)))))
                   (k . failWith))
                 (k . failWith)
               _ -> k (Left (ms (show (map identityProvider identities)))))
            (k . failWith))
          (k . failWith))
        (k . failWith)
    )
  , ( "auth: signInWithIdToken, with a nonce", \k ->
      idToken ("signed-" <> rid) idTokenEmail (Just "a nonce")
        (\token -> Then $ signInWithIdToken (idTokenCredentials "keycloak" token) { idtNonce = Just "a nonce" }
          (\d -> Then $ signInWithPassword (SignInCredentials (Email email) (Password password))
            (\_ -> k (expect (isJust (adSession d) && userEmail (adUser d) == idTokenEmail) (userEmail (adUser d))))
            (k . failWith))
          (k . failWith))
        (k . failWith)
    )
  , ( "auth: signInWithIdToken, with the wrong nonce", \k ->
      idToken ("signed-" <> rid) idTokenEmail (Just "a nonce")
        (\token -> Then $ signInWithIdToken (idTokenCredentials "keycloak" token) { idtNonce = Just "another nonce" }
          (\_ -> k (Left "signed in"))
          (\e -> k (expect (errStatus e == Just 400 && mentions ["nonce"] (errMessage e)) (showError e))))
        (k . failWith)
    )
  , ( "auth: exchangeCodeForSession, with a magic link's code", \k ->
      signInWithOtp (OtpEmail (Email pkceEmail)) defaultOtpOptions { otpEmailRedirectTo = Just site }
        (Then $ withSink $ \sink -> do
          code <- linkCode ("to:" <> pkceEmail)
          sink $ case code of
            Left err -> k (Left err)
            Right c -> Then $ exchangeCodeForSession c
              (\d -> Then $ signInWithPassword (SignInCredentials (Email email) (Password password))
                (\_ -> k (expect (isJust (adSession d) && userEmail (adUser d) == pkceEmail) (userEmail (adUser d))))
                (k . failWith))
              (k . failWith))
        (k . failWith)
    )
  , ( "auth: resetPasswordForEmail, then the email's code", \k ->
      resetPasswordForEmail (Email email) defaultResetPasswordOptions { rpoRedirectTo = Just site }
        (Then $ withSink $ \sink -> do
          code <- linkCode ("to:" <> email <> " subject:reset")
          sink $ case code of
            Left err -> k (Left err)
            Right c -> Then $ exchangeCodeForSession c
              (\d -> k (expect (isJust (adSession d) && userEmail (adUser d) == email) (userEmail (adUser d))))
              (k . failWith))
        (k . failWith)
    )
  , ( "auth: signInWithSSO, which needs SAML (the CLI's stack has none)", \k ->
      signInWithSSO (SSODomain "example.com") defaultSSOOptions { ssoSkipBrowserRedirect = Just True }
        (\url -> k (Left url))
        (\e -> k (expect (errStatus e == Just 404 && mentions ["saml 2.0 is disabled"] (errMessage e)) (showError e)))
    )
  , ( "auth: initialize, stopAutoRefresh and startAutoRefresh", \k ->
      initialize
        (Then $ stopAutoRefresh (Then $ startAutoRefresh (k (Right "done")) (k . failWith)) (k . failWith))
        (k . failWith)
    )
  , ( "auth: mfaEnroll, mfaChallengeAndVerify, mfaChallenge and mfaVerify", \k ->
      mfaEnroll (EnrollTotp (Just ("phone " <> rid)) Nothing)
        (\enrolled -> case enrolledTotp enrolled of
           Nothing -> k (Left (ms (show enrolled)))
           Just totp -> ThenIO $ do
             code <- totpCode (totpSecret totp)
             pure $ Then $ mfaChallengeAndVerify (enrolledId enrolled) code
               (\_ -> Then $ mfaChallenge (enrolledId enrolled) defaultMfaChallengeOptions
                 (\challenge -> ThenIO $ do
                   code' <- totpCode (totpSecret totp)
                   pure $ Then $ mfaVerify (enrolledId enrolled) (challengeId challenge) (MfaCode code')
                     (\user -> k (expect (userEmail user == email && challengeType challenge == "totp" && "data:image/svg+xml" `isPrefixOf` fromMisoString (totpQrCode totp)) (ms (show challenge))))
                     (k . failWith))
                 (k . failWith))
               (k . failWith))
        (k . failWith)
    )
  , ( "auth: mfaGetAuthenticatorAssuranceLevel and mfaListFactors", \k ->
      mfaGetAuthenticatorAssuranceLevel
        (\level -> Then $ mfaListFactors
          (\factors -> k (expect (aalCurrent level == Just "aal2" && map (\f -> (factorType f, factorStatus f)) factors == [("totp", "verified")]) (ms (show (level, factors)))))
          (k . failWith))
        (k . failWith)
    )
  , ( "auth: mfaUnenroll", \k ->
      mfaListFactors
        (\case
           [factor] -> Then $ mfaUnenroll (factorId factor)
             (Then $ mfaListFactors (\factors -> k (expect (null factors) (ms (show factors)))) (k . failWith))
             (k . failWith)
           factors -> k (Left (ms (show factors))))
        (k . failWith)
    )
  , ( "auth: authStateSub saw PasswordRecovery and MfaChallengeVerified", \k -> do
      events <- authEvents <$> get
      io (pure (k (expect (all (`elem` events) [PasswordRecovery, MfaChallengeVerified]) (ms (show events)))))
    )
  , ( "auth: registerPasskey, passkeyList and passkeyUpdate", \k ->
      registerPasskey
        (\passkey -> Then $ passkeyList
          (\passkeys -> Then $ passkeyUpdate (passkeyId passkey) "the tests' passkey"
            (\renamed -> k (expect (map passkeyId passkeys == [passkeyId passkey] && passkeyFriendlyName renamed == Just "the tests' passkey") (ms (show (passkeys, renamed)))))
            (k . failWith))
          (k . failWith))
        (k . failWith)
    )
  , ( "auth: passkeyStartRegistration, and a bad credential", \k ->
      passkeyStartRegistration
        (\started -> case field "challenge_id" started of
           Success (String challenge) -> Then $ passkeyVerifyRegistration challenge (object [ "id" .= ("bad" :: MisoString) ])
             (\p -> k (Left (ms (show p))))
             (\e -> k (expect (isJust (errStatus e)) (showError e)))
           _ -> k (Left (encode started)))
        (k . failWith)
    )
  , ( "auth: signInWithPasskey", \k ->
      signOut defaultSignOutOptions
        (Then $ signInWithPasskey defaultPasskeyOptions
          (\d -> k (expect (isJust (adSession d) && userEmail (adUser d) == email) (userEmail (adUser d))))
          (k . failWith))
        (k . failWith)
    )
  , ( "auth: passkeyStartAuthentication, and a bad credential", \k ->
      passkeyStartAuthentication Nothing
        (\started -> case field "challenge_id" started of
           Success (String challenge) -> Then $ passkeyVerifyAuthentication challenge (object [ "id" .= ("bad" :: MisoString) ])
             (\_ -> k (Left "signed in"))
             (\e -> k (expect (isJust (errStatus e)) (showError e)))
           _ -> k (Left (encode started)))
        (k . failWith)
    )
  , ( "auth: passkeyDelete", \k ->
      passkeyList
        (\case
           [passkey] -> Then $ passkeyDelete (passkeyId passkey)
             (Then $ passkeyList (\passkeys -> k (expect (null passkeys) (ms (show passkeys)))) (k . failWith))
             (k . failWith)
           passkeys -> k (Left (ms (show passkeys))))
        (k . failWith)
    )
  , ( "auth: the OAuth server: details, approve, grants, revoke", \k ->
      withSink $ \sink -> do
        started <- fetchJSON "/oauth-test/authorization"
        sink $ case (field "authorization_id" started, field "client_id" started) of
          (Success (String authorization), Success (String client)) -> Then $
            oauthGetAuthorizationDetails authorization
              (\details -> Then $ oauthApproveAuthorization authorization True
                (\approved -> Then $ oauthListGrants
                  (\grants -> Then $ oauthRevokeGrant client
                    (Then $ oauthListGrants
                      (\grants' -> k (expect (client `isInfixOf'` encode details && "code=" `isInfixOf'` encode approved && client `isInfixOf'` encode grants && not (client `isInfixOf'` encode grants')) (encode [details, approved, toJSON grants, toJSON grants'])))
                      (k . failWith))
                    (k . failWith))
                  (k . failWith))
                (k . failWith))
              (k . failWith)
          _ -> k (Left (encode started))
    )
  , ( "auth: the OAuth server: deny", \k ->
      withSink $ \sink -> do
        started <- fetchJSON "/oauth-test/authorization"
        sink $ case field "authorization_id" started of
          Success (String authorization) -> Then $
            oauthGetAuthorizationDetails authorization
              (\_ -> Then $ oauthDenyAuthorization authorization True
                (\denied -> k (expect ("access_denied" `isInfixOf'` encode denied) (encode denied)))
                (k . failWith))
              (k . failWith)
          _ -> k (Left (encode started))
    )
  , ( "auth: signInWithWeb3 (Solana)", \k ->
      io $ do
        wallet <- testWallet
        pure $ Then $
          signInWithWeb3 Solana defaultWeb3Options { w3Wallet = Just wallet, w3Statement = Just "Sign in to the tests" }
            (\d -> k (expect (isJust (adSession d)) (userId (adUser d))))
            (k . failWith)
    )
  , ( "auth: parseAuthChangeEvent", \k ->
      let names_ = ["INITIAL_SESSION", "SIGNED_IN", "SIGNED_OUT", "PASSWORD_RECOVERY", "TOKEN_REFRESHED", "USER_UPDATED", "MFA_CHALLENGE_VERIFIED", "NEW"]
          events = map parseAuthChangeEvent names_
      in io (pure (k (expect (events == [InitialSession, SignedIn, SignedOut, PasswordRecovery, TokenRefreshed, UserUpdated, MfaChallengeVerified, UnknownAuthEvent "NEW"]) (ms (show events)))))
    )
  , ( "auth: dispose", \k ->
      dispose (k (Right "disposed")) (k . failWith)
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
    info = rid <> "/info.txt"
    rolled = "rolled-" <> rid
    [m1, m2] = [ t <> "-" <> rid | t <- ["max1", "max2"] ]
    rest = "rest-" <> rid
    hall = "hall-" <> rid
    doomed = "doomed-" <> rid
    nobody = "nobody-" <> rid
    leaving = "leaving-" <> rid
    signed = rid <> "/signed.txt"
    made = "made-" <> rid
    [w1, w2, u1] = [ t <> "-" <> rid | t <- ["with1", "with2", "upsert"] ]
    pkceEmail = "pkce-" <> email
    idTokenEmail = "id-token-" <> email
    site = "http://localhost:55380/"
    things f = DB.from "things" & DB.select "*" & f & DB.order "id" DB.Asc
    tags v = case field "thing_tags" v of
      Success (Array xs) -> Just xs
      _ -> Nothing
    has = \case
      Success _ -> True
      _ -> False
    isUrl = \case
      Success (String url) -> "http" `isPrefixOf` fromMisoString url
      _ -> False
-----------------------------------------------------------------------------
-- | The names of rows.
names :: [Value] -> [MisoString]
names rows = [ n | row <- rows, Success (String n) <- [field "name" row] ]
-----------------------------------------------------------------------------
isInfixOf' :: MisoString -> MisoString -> Bool
isInfixOf' a b = fromMisoString a `isInfixOf` (fromMisoString b :: String)
-----------------------------------------------------------------------------
-- | The message mentions one of the words (in any case).
mentions :: [String] -> MisoString -> Bool
mentions words_ message = any (`isInfixOf` map toLower (fromMisoString message)) words_
-----------------------------------------------------------------------------
-- | An authenticator app's code now (globalThis.totp, in index.html).
totpCode :: MisoString -> IO MisoString
totpCode secret = do
  global <- jsg "globalThis"
  fromJSValUnchecked =<< await =<< (global # "totp" $ [secret])
-----------------------------------------------------------------------------
-- | A Solana wallet with a new key (globalThis.testWallet, in index.html).
testWallet :: IO JSVal
testWallet = do
  global <- jsg "globalThis"
  await =<< (global # "testWallet" $ ())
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
