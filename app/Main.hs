-----------------------------------------------------------------------------
{-# LANGUAGE CPP               #-}
{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
-----------------------------------------------------------------------------
-- | A todo list kept in Supabase.  Sign in with a password, a magic link,
-- GitHub, or anonymously; then add, edit, check off and delete todos, which
-- row level security keeps to their user, and see the changes made in
-- another tab (or on another device) live, with Realtime.
--
-- static/index.html makes the client (globalThis.supabase), and
-- tests/supabase/migrations has the table.
-----------------------------------------------------------------------------
module Main where
-----------------------------------------------------------------------------
import           Control.Monad (unless, when)
import           Data.Foldable (forM_)
import           Data.Function ((&))
import           Data.List (find)
import           Data.Maybe (isJust)
import           Miso hiding (Object (..))
import qualified Miso.Html.Element as H
import qualified Miso.Html.Event as E
import qualified Miso.Html.Property as P
import           Miso.JSON
import qualified Miso.String as S
-----------------------------------------------------------------------------
import           Supabase.Miso.Auth
import           Supabase.Miso.Core (SupabaseError (..))
import qualified Supabase.Miso.Database as DB
import           Supabase.Miso.Realtime
-----------------------------------------------------------------------------
#ifdef WASM
foreign export javascript "hs_start" main :: IO ()
#endif
-----------------------------------------------------------------------------
main :: IO ()
main = startApp defaultEvents app
-----------------------------------------------------------------------------
app :: App Model Action
app = (component emptyModel update_ view_)
  { subs = [ authStateSub AuthChanged Failed ]
  , mount = Just Start
  }
-----------------------------------------------------------------------------
-- | A row of the todos table.
data Todo
  = Todo
  { todoId      :: Int
  , todoTask    :: MisoString
  , todoDone    :: Bool
  , todoVersion :: Int
  -- ^ One more at each update (the migration's trigger)
  } deriving (Eq)
-----------------------------------------------------------------------------
instance FromJSON Todo where
  parseJSON = withObject "Todo" $ \o ->
    Todo <$> o .: "id" <*> o .: "task" <*> o .: "is_complete" <*> o .: "version"
-----------------------------------------------------------------------------
data Model
  = Model
  { modelUser     :: Maybe User
  -- ^ The signed in user
  , modelReady    :: Bool
  -- ^ The auth state is known (authStateSub's first event)
  , modelPage     :: MisoString
  -- ^ This page's URL: where a magic link, or GitHub, sends the user back
  , modelEmail    :: MisoString
  , modelPassword :: MisoString
  , modelTodos    :: [Todo]
  , modelTask     :: MisoString
  , modelNotice   :: Maybe MisoString
  , modelProblem  :: Maybe MisoString
  , modelLoading  :: Bool
  -- ^ The user's todos are on their way
  , modelLive     :: Bool
  -- ^ The todos' changes are heard (Realtime)
  , modelEditing  :: Maybe (Int, MisoString)
  -- ^ The todo being edited, and its text so far
  } deriving (Eq)
-----------------------------------------------------------------------------
emptyModel :: Model
emptyModel = Model Nothing False "" "" "" [] "" Nothing Nothing False False Nothing
-----------------------------------------------------------------------------
data Action
  = Start
  | SetPage MisoString
  | AuthChanged AuthChangeEvent (Maybe Session)
  | SetEmail MisoString
  | SetPassword MisoString
  | SignIn
  | SignUp
  | SignedUp AuthData
  | SendLink
  | LinkSent
  | WithGitHub
  | Anonymously
  | SignOut
  -- the answers for a user (their id): dropped if another user (or none)
  -- is signed in by the time they come
  | GotTodos MisoString [Todo]
  | NotFetched MisoString SupabaseError
  | SetTask MisoString
  | Add
  | Added MisoString Todo
  | NotAdded MisoString SupabaseError
  | Toggle Todo
  | Edit Todo
  | SetEdit MisoString
  | SaveEdit
  | CancelEdit
  -- a todo as the database has it after an update, or as it was before
  -- one that failed
  | Updated MisoString Todo
  | NotUpdated Todo SupabaseError
  | Delete Todo
  | Deleted Int
  -- Realtime: a change of a todo, the server's messages, the channel's state
  | Changed Change
  | Heard Value
  | ChannelChanged ChannelStatus
  | Failed SupabaseError
  | Ignore
-----------------------------------------------------------------------------
update_ :: Action -> Effect () () Model Action
update_ = \case
  Start ->
    io (SetPage <$> currentPage)
  SetPage page ->
    modify (\m -> m { modelPage = page })
  -- authStateSub: the session at start (from local storage, or from the
  -- URL a magic link or GitHub came back to), then at every sign in or out
  AuthChanged _ session -> do
    m <- get
    let user = sessionUser <$> session
    -- signed in: the password is not kept (nor shown again after signing out)
    put m { modelUser = user, modelReady = True, modelPassword = maybe (modelPassword m) (const "") user }
    -- another user (or none): not the last one's todos, even for a moment
    when (fmap userId user /= fmap userId (modelUser m)) $ do
      modify (\m' -> m' { modelTodos = [], modelEditing = Nothing, modelLoading = isJust user })
      forM_ user (fetchTodos . userId)
    -- the todos' changes, live, while someone is signed in (supabase-js
    -- gives the channel the user's token, for row level security)
    case (modelUser m, user) of
      (Nothing, Just _) -> startSub todosChannel todoChanges
      (Just _, Nothing) -> do
        stopSub todosChannel
        modify (\m' -> m' { modelLive = False })
      _ -> pure ()
  SetEmail email ->
    modify (\m -> m { modelEmail = email })
  SetPassword password ->
    modify (\m -> m { modelPassword = password })
  -- authStateSub hears a sign in, so its answer is not needed
  SignIn -> do
    clearMessages
    m <- get
    signInWithPassword
      (SignInCredentials (Email (modelEmail m)) (Password (modelPassword m)))
      (const Ignore)
      Failed
  SignUp -> do
    clearMessages
    m <- get
    let options = defaultSignUpEmailOptions { sueEmailRedirectTo = Just (modelPage m) }
    signUpEmail (SignUpEmail (Email (modelEmail m)) (modelPassword m) (Just options)) SignedUp Failed
  -- no session until the email is confirmed, when the project asks for that
  SignedUp authData ->
    case adSession authData of
      Nothing -> notice "Check your email for the link that confirms your account."
      Just _ -> pure ()
  SendLink -> do
    clearMessages
    m <- get
    signInWithOtp (OtpEmail (Email (modelEmail m)))
      defaultOtpOptions { otpEmailRedirectTo = Just (modelPage m) }
      LinkSent
      Failed
  LinkSent ->
    notice "Check your email for the sign-in link."
  -- the page goes to GitHub, which sends the user back here
  WithGitHub -> do
    clearMessages
    m <- get
    signInWithOAuth "github" defaultOAuthOptions { oauthRedirectTo = Just (modelPage m) } (const Ignore) Failed
  Anonymously -> do
    clearMessages
    signInAnonymously defaultAnonymousOptions (const Ignore) Failed
  SignOut -> do
    clearMessages
    signOut defaultSignOutOptions Ignore Failed
  GotTodos uid todos ->
    forUser uid (\m -> m { modelTodos = todos, modelLoading = False })
  NotFetched uid err -> do
    forUser uid (\m -> m { modelLoading = False })
    update_ (Failed err)
  SetTask task ->
    modify (\m -> m { modelTask = task })
  -- insert the row, and answer it, with its id
  Add -> do
    clearMessages
    m <- get
    let task = S.strip (modelTask m)
    case modelUser m of
      Just user | not (S.null task) -> do
        modify (\m' -> m' { modelTask = "" })
        DB.runQuery (DB.from "todos" & DB.insert (object [ "task" .= task ]) & DB.select "*" & DB.single) (Added (userId user)) (NotAdded task)
      _ -> pure ()
  Added uid todo ->
    forUser uid (upsertTodo todo)
  -- the task back in its field, to try again
  NotAdded task err -> do
    modify (\m -> m { modelTask = if S.null (modelTask m) then task else modelTask m })
    update_ (Failed err)
  -- the box shows the change at once (so a second click, before the
  -- answer, changes it back), and goes back if the update fails
  Toggle todo -> do
    clearMessages
    m <- get
    -- the todo as it is now, not as the view had it: a second click can
    -- come before the first one's render
    forM_ ((,) <$> modelUser m <*> find ((== todoId todo) . todoId) (modelTodos m)) $ \(user, current) -> do
      let toggled = current { todoDone = not (todoDone current) }
      modify (replaceTodo toggled)
      DB.runQuery
        ( DB.from "todos"
        & DB.update (object [ "is_complete" .= todoDone toggled ])
        & DB.eq "id" (todoId todo)
        & DB.select "*"
        & DB.single
        )
        (Updated (userId user))
        (NotUpdated current)
  Edit todo ->
    modify (\m -> m { modelEditing = Just (todoId todo, todoTask todo) })
  SetEdit task ->
    modify (\m -> m { modelEditing = fmap (\(i, _) -> (i, task)) (modelEditing m) })
  CancelEdit ->
    modify (\m -> m { modelEditing = Nothing })
  -- the new text shows at once, and goes back if the update fails
  SaveEdit -> do
    clearMessages
    m <- get
    modify (\m' -> m' { modelEditing = Nothing })
    forM_ (modelEditing m) $ \(i, typed) ->
      forM_ ((,) <$> modelUser m <*> find ((== i) . todoId) (modelTodos m)) $ \(user, todo) -> do
        let task = S.strip typed
        unless (S.null task || task == todoTask todo) $ do
          modify (replaceTodo todo { todoTask = task })
          DB.runQuery
            ( DB.from "todos"
            & DB.update (object [ "task" .= task ])
            & DB.eq "id" i
            & DB.select "*"
            & DB.single
            )
            (Updated (userId user))
            (NotUpdated todo)
  Updated uid todo ->
    forUser uid (newerTodo todo)
  NotUpdated todo err -> do
    modify (replaceTodo todo)
    update_ (Failed err)
  Delete todo -> do
    clearMessages
    DB.runQuery_ (DB.from "todos" & DB.delete & DB.eq "id" (todoId todo)) (Deleted (todoId todo)) Failed
  Deleted i ->
    modify (\m -> m { modelTodos = filter ((/= i) . todoId) (modelTodos m) })
  -- a change made elsewhere (another tab, another device), or here: row
  -- level security sends the user's rows, and anyone's deletes (by id,
  -- which match none of the user's todos)
  Changed change -> do
    m <- get
    case changeEvent change of
      DeleteEvent ->
        forM_ (rowField "id" (changeOld change) >>= fromValue) $ \i ->
          modify (\m' -> m' { modelTodos = filter ((/= i) . todoId) (modelTodos m') })
      _ ->
        forM_ (fromValue (changeNew change)) $ \todo ->
          when (rowField "user_id" (changeNew change) == fmap (String . userId) (modelUser m)) $
            modify (upsertTodo todo)
  -- live once the server says changes are heard (after the channel
  -- subscribes)
  Heard message ->
    when (rowField "extension" message == Just (String "postgres_changes")
            && rowField "status" message == Just (String "ok")) $
      modify (\m -> m { modelLive = True })
  ChannelChanged status ->
    case status of
      ChannelSubscribed -> pure ()
      ChannelError message ->
        modify (\m -> m { modelLive = False, modelProblem = Just ("Live updates: " <> message) })
      _ -> modify (\m -> m { modelLive = False })
  Failed err ->
    modify (\m -> m { modelNotice = Nothing, modelProblem = Just (errMessage err) })
  Ignore ->
    pure ()
-----------------------------------------------------------------------------
-- | The user's todos (row level security answers only theirs), oldest first.
fetchTodos :: MisoString -> Effect () () Model Action
fetchTodos uid =
  DB.runQuery (DB.from "todos" & DB.select "*" & DB.order "inserted_at" DB.Asc) (GotTodos uid) (NotFetched uid)
-----------------------------------------------------------------------------
-- | The todos' changes (the table is in the supabase_realtime publication),
-- and the server's messages about them.
todoChanges :: Sub Model Action
todoChanges =
  channelSub "todos" defaultChannelOptions
    [ OnPostgresChanges (postgresChanges "todos") Changed
    , OnSystem Heard
    ]
    ChannelChanged
-----------------------------------------------------------------------------
todosChannel :: MisoString
todosChannel = "todos"
-----------------------------------------------------------------------------
-- | A change for the user of the id, if they are still signed in.
forUser :: MisoString -> (Model -> Model) -> Effect () () Model Action
forUser uid change =
  modify (\m -> if fmap userId (modelUser m) == Just uid then change m else m)
-----------------------------------------------------------------------------
-- | The todo of its id, replaced.
replaceTodo :: Todo -> Model -> Model
replaceTodo todo m = m { modelTodos = [ if todoId t == todoId todo then todo else t | t <- modelTodos m ] }
-----------------------------------------------------------------------------
-- | The todo of its id, replaced by this one as the database has it, if it
-- is a later version: an answer, or Realtime's news of a change, can come
-- after a later change's (as this client's own changes come back), and
-- would undo it.
newerTodo :: Todo -> Model -> Model
newerTodo todo m = m { modelTodos = [ if todoId t == todoId todo && todoVersion t < todoVersion todo then todo else t | t <- modelTodos m ] }
-----------------------------------------------------------------------------
-- | The todo of its id, replaced if this is a later version, or added at
-- the end (a todo added here comes back as a change too).
upsertTodo :: Todo -> Model -> Model
upsertTodo todo m
  | any ((== todoId todo) . todoId) (modelTodos m) = newerTodo todo m
  | otherwise = m { modelTodos = modelTodos m ++ [todo] }
-----------------------------------------------------------------------------
-- | A field of a row (or of a message), if it has it.
rowField :: MisoString -> Value -> Maybe Value
rowField key = parseMaybe (withObject "row" (\o -> o .: key))
-----------------------------------------------------------------------------
fromValue :: FromJSON a => Value -> Maybe a
fromValue value = case fromJSON value of
  Success a -> Just a
  Error _ -> Nothing
-----------------------------------------------------------------------------
clearMessages :: Effect () () Model Action
clearMessages = modify (\m -> m { modelNotice = Nothing, modelProblem = Nothing })
-----------------------------------------------------------------------------
notice :: MisoString -> Effect () () Model Action
notice message = modify (\m -> m { modelNotice = Just message })
-----------------------------------------------------------------------------
-- | This page's URL, without its query or fragment.
currentPage :: IO MisoString
currentPage = do
  location <- jsg "location"
  origin <- fromJSValUnchecked =<< location ! "origin"
  path <- fromJSValUnchecked =<< location ! "pathname"
  pure (origin <> path)
-----------------------------------------------------------------------------
view_ :: Model -> View () () Model Action
view_ m = H.main_ []
  [ H.h1_ [] [ "Todos" ]
  , maybe (text "") (\message -> H.p_ [ P.class_ "notice" ] [ text message ]) (modelNotice m)
  , maybe (text "") (\message -> H.p_ [ P.class_ "problem" ] [ text message ]) (modelProblem m)
  , if not (modelReady m)
      then H.p_ [] [ "Loading..." ]
      else maybe (signInView m) (todosView m) (modelUser m)
  ]
-----------------------------------------------------------------------------
signInView :: Model -> View () () Model Action
signInView m = H.section_ []
  [ H.form_ [ P.class_ "sign-in", E.onSubmit SignIn ]
    [ H.input_
      [ P.type_ "email", P.placeholder_ "Email", P.autocomplete_ "email"
      , P.value_ (modelEmail m), E.onInput SetEmail
      ]
    , H.input_
      [ P.type_ "password", P.placeholder_ "Password"
      , P.value_ (modelPassword m), E.onInput SetPassword
      ]
    , H.div_ [ P.class_ "row" ]
      [ H.button_ [ P.type_ "submit" ] [ "Sign in" ]
      , H.button_ [ P.type_ "button", E.onClick SignUp ] [ "Sign up" ]
      ]
    ]
  , H.p_ [ P.class_ "or" ] [ "or" ]
  , H.button_ [ P.class_ "other", E.onClick SendLink ] [ "Email me a sign-in link" ]
  , H.button_ [ P.class_ "other", E.onClick WithGitHub ] [ "Continue with GitHub" ]
  , H.p_ [ P.class_ "hint" ] [ "GitHub needs an OAuth app first: see the README." ]
  , H.button_ [ P.class_ "other", E.onClick Anonymously ] [ "Try it without an account" ]
  ]
-----------------------------------------------------------------------------
todosView :: Model -> User -> View () () Model Action
todosView m user = H.section_ []
  [ H.div_ [ P.class_ "row who" ]
    [ H.span_ [] [ text (whoIs user) ]
    , if modelLive m then H.span_ [ P.class_ "live" ] [ "Live" ] else text ""
    , H.button_ [ E.onClick SignOut ] [ "Sign out" ]
    ]
  , H.form_ [ P.class_ "row add", E.onSubmit Add ]
    [ H.input_
      [ P.placeholder_ "What needs doing?", P.autofocus_ True
      , P.value_ (modelTask m), E.onInput SetTask
      ]
    , H.button_ [ P.type_ "submit" ] [ "Add" ]
    ]
  , if modelLoading m
      then H.p_ [ P.class_ "empty" ] [ "Loading..." ]
      else if null (modelTodos m)
        then H.p_ [ P.class_ "empty" ] [ "Nothing to do." ]
        else H.ul_ [] (map (todoView (modelEditing m)) (modelTodos m))
  ]
-----------------------------------------------------------------------------
-- | A todo, or the form that edits it.
todoView :: Maybe (Int, MisoString) -> Todo -> View () () Model Action
todoView editing todo = case editing of
  Just (i, task) | i == todoId todo ->
    H.li_ []
      [ H.form_ [ P.class_ "row", E.onSubmit SaveEdit ]
        [ H.input_ [ P.value_ task, E.onInput SetEdit, P.autofocus_ True ]
        , H.button_ [ P.type_ "submit" ] [ "Save" ]
        , H.button_ [ P.type_ "button", E.onClick CancelEdit ] [ "Cancel" ]
        ]
      ]
  _ ->
    H.li_ []
      [ H.label_ []
        [ H.input_ [ P.type_ "checkbox", P.checked_ (todoDone todo), E.onClick (Toggle todo) ]
        , H.span_ [ P.class_ (if todoDone todo then "done" else "") ] [ text (todoTask todo) ]
        ]
      , H.div_ [ P.class_ "row" ]
        [ H.button_ [ P.class_ "edit", E.onClick (Edit todo) ] [ "Edit" ]
        , H.button_ [ P.class_ "delete", E.onClick (Delete todo) ] [ "Delete" ]
        ]
      ]
-----------------------------------------------------------------------------
whoIs :: User -> MisoString
whoIs user
  | userIsAnonymous user = "Signed in anonymously"
  | not (S.null (userEmail user)) = "Signed in as " <> userEmail user
  | otherwise = "Signed in as " <> userPhone user
-----------------------------------------------------------------------------
