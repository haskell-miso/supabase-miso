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
import           Control.Monad (when)
import           Data.IORef (atomicModifyIORef', newIORef)
import           Data.List (isInfixOf, isPrefixOf)
import qualified Data.Map.Strict as M
import           Data.Maybe (isJust)
import           Miso hiding (Object (..))
import qualified Miso.Html.Element as H
import qualified Miso.DSL as DSL
import qualified Miso.Html.Property as P
import           Miso.JSON
import           Miso.String (MisoString, fromMisoString, ms)
-----------------------------------------------------------------------------
import           Supabase.Miso.Auth
import           Supabase.Miso.Core
import           Supabase.Miso.Database
import           Supabase.Miso.Storage
-----------------------------------------------------------------------------
main :: IO ()
main = startApp defaultEvents app
-----------------------------------------------------------------------------
app :: App Model Action
app = (component (Model [] 0 False "") update_ view_) { mount = Just Load }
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
  } deriving (Eq)
-----------------------------------------------------------------------------
data Action
  = Load
  | Begin MisoString
  | Then Eff
  | ThenIO (IO Action)
  | Done Int Check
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
-- | The todos of an answer, as (task, is_complete).
todos :: Value -> Maybe [(MisoString, Bool)]
todos value = case fromJSON value of
  Success rows -> mapM todo rows
  Error _ -> Nothing
  where
    todo row = case row of
      Object _ -> case (fromJSON =<< field "task" row, fromJSON =<< field "is_complete" row) of
        (Success task, Success done) -> Just (task, done)
        _ -> Nothing
      _ -> Nothing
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
  , ( "database: insert answers no data", \k ->
      insert "todos" (object [ "task" .= task ]) (InsertOptions Nothing Nothing)
        (\v -> k (expect (v == Null) (encode v)))
        (k . failWith)
    )
  , ( "database: select with a filter", \k ->
      selectWithFilters "todos" "task, is_complete" [ eq "task" task ] (FetchOptions Nothing Nothing)
        (\v -> k (expect (todos v == Just [(task, False)]) (encode v)))
        (k . failWith)
    )
  , ( "database: update, then select", \k ->
      updateTable "todos" (object [ "is_complete" .= True ]) [ eq "task" task ] (UpdateOptions Nothing)
        (\_ -> Then $
          selectWithFilters "todos" "task, is_complete" [ eq "task" task ] (FetchOptions Nothing Nothing)
            (\v -> k (expect (todos v == Just [(task, True)]) (encode v)))
            (k . failWith))
        (k . failWith)
    )
  , ( "database: a check constraint is 23514", \k ->
      insert "todos" (object [ "task" .= ("" :: MisoString) ]) (InsertOptions Nothing Nothing)
        (\_ -> k (Left "inserted an empty task"))
        (\e -> k (expect (errCode e == Just "23514" && errStatus e == Just 400) (showError e)))
    )
  , ( "database: row level security is 42501", \k ->
      insert "todos" (object [ "task" .= task, "user_id" .= ("00000000-0000-0000-0000-000000000000" :: MisoString) ])
        (InsertOptions Nothing Nothing)
        (\_ -> k (Left "inserted a todo of another user"))
        (\e -> k (expect (errCode e == Just "42501" && "row-level security" `isInfixOf` fromMisoString (errMessage e)) (showError e)))
    )
  , ( "database: an answer that does not decode is an error", \k ->
      callSupabase [ method "from" ["todos" :: MisoString], method "select" ["task" :: MisoString] ]
        (\n -> k (Left (ms (show (n :: Int)))))
        (\e -> k (expect (errCode e == Nothing) (errMessage e)))
    )
  , ( "database: delete, then select", \k ->
      deleteFrom "todos" [ eq "task" task ] (DeleteOptions Nothing)
        (\_ -> Then $
          selectWithFilters "todos" "task, is_complete" [ eq "task" task ] (FetchOptions Nothing Nothing)
            (\v -> k (expect (todos v == Just []) (encode v)))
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
              deleteFiles "tests" [ path, rid <> "/moved.txt" ]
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
  ]
  where
    email = "test-" <> rid <> "@example.com"
    password = "a password for the tests"
    task = "Buy milk " <> rid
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
