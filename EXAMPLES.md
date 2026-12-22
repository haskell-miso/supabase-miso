# Supabase-Miso Examples

This document provides examples of how to use the database and authentication functions in `supabase-miso`.

## Table of Contents

### Authentication

- [The auth state](#the-auth-state)
- [Email and password](#email-and-password)
- [Magic links and one-time passwords](#magic-links-and-one-time-passwords)
- [OAuth](#oauth)
- [Anonymous users](#anonymous-users)
- [The user and the session](#the-user-and-the-session)

### Realtime

- [Postgres changes](#postgres-changes)
- [Broadcast](#broadcast)
- [Presence](#presence)

### Edge Functions

- [Invoke a function](#invoke-a-function)

### Database

- [Select](#select)
- [Insert, update, upsert and delete](#insert-update-upsert-and-delete)
- [Filters](#filters)
- [Counts](#counts)
- [Postgres functions](#postgres-functions)
- [Errors](#errors)

---

## Authentication

`Supabase.Miso.Auth` signs users in and out. Each function takes the action for its answer and one for its error (a `SupabaseError`); most answers can be left to `authStateSub`, which hears every sign in and out. `app/Main.hs` is a whole app with these sign-ins.

### The auth state

`authStateSub` is a `Sub`: it calls back with the event and the session at every change, from the `InitialSession` on (the session supabase-js kept in local storage, or the one a magic link or OAuth brought back in the URL; none when signed out). The listener goes when the component unmounts.

```haskell
import Supabase.Miso.Auth
import Supabase.Miso.Core (SupabaseError (..))

data Model = Model { user :: Maybe User, ready :: Bool } deriving Eq

data Action
  = AuthChanged AuthChangeEvent (Maybe Session)
  | Failed SupabaseError
  | Ignore

app :: App Model Action
app = (component (Model Nothing False) update_ view_)
  { subs = [ authStateSub AuthChanged Failed ] }

update_ :: Action -> Effect () () Model Action
update_ = \case
  AuthChanged _ session ->
    modify (\m -> m { user = sessionUser <$> session, ready = True })
  Failed err ->
    io_ (consoleError (errMessage err))
  Ignore ->
    pure ()
```

`onAuthStateChange` is the same as an effect, which answers a `Subscription` to stop it with.

### Email and password

```haskell
-- Sign up: no session until the email is confirmed, when the project asks for that
signUpEmail (SignUpEmail (Email email) password (Just defaultSignUpEmailOptions { sueEmailRedirectTo = Just "https://example.com/" }))
  SignedUp   -- AuthData -> Action
  Failed

-- Sign in (authStateSub hears it)
signInWithPassword (SignInCredentials (Email email) (Password password)) (const Ignore) $ \err ->
  case errCode err of
    Just "invalid_credentials" -> WrongPassword
    Just "email_not_confirmed" -> ConfirmFirst
    _ -> Failed err

-- A phone and a password
signInWithPhonePassword (PhoneCredentials (Phone "15555550123") (Password password)) (const Ignore) Failed
```

### Magic links and one-time passwords

```haskell
-- Email a sign-in link, which comes back to the redirect URL signed in
signInWithOtp (OtpEmail (Email email)) defaultOtpOptions { otpEmailRedirectTo = Just "https://example.com/" } LinkSent Failed

-- Text a code, then sign in with it
signInWithOtp (OtpPhone (Phone "15555550123")) defaultOtpOptions CodeSent Failed
verifyOtp (VerifyPhone (Phone "15555550123") code SmsOtp) (const Ignore) Failed

-- An email's code (an email template with {{ .Token }}), or its link's
-- token hash (a template that links to your page with {{ .TokenHash }})
verifyOtp (VerifyEmail (Email email) code EmailOtp) (const Ignore) Failed
verifyOtp (VerifyTokenHash hash EmailOtp) (const Ignore) Failed

-- Send a sign up's confirmation again
resend (ResendSignup (Email email)) defaultResendOptions Resent Failed
```

`otpShouldCreateUser = Just False` sends a link only to a user there already.

### OAuth

The provider must be enabled in the project (Authentication > Providers), with the redirect URL in its allow list (Authentication > URL Configuration).

```haskell
-- The page goes to GitHub, which sends the user back signed in
signInWithOAuth "github" defaultOAuthOptions { oauthRedirectTo = Just "https://example.com/" } (const Ignore) Failed

-- Scopes, and the URL without going to it
signInWithOAuth "google" defaultOAuthOptions { oauthScopes = Just "email profile", oauthSkipBrowserRedirect = Just True } GotUrl Failed
```

### Anonymous users

The project must allow anonymous sign-ins (Authentication > Sign In / Providers). The user is `userIsAnonymous` until it is given an email or a phone with `updateUser`.

```haskell
signInAnonymously defaultAnonymousOptions (const Ignore) Failed

-- Keep the account: an email (confirmed first, when the project asks for that)
updateUser defaultUserAttributes { uaEmail = Just (Email email) } UserSaved Failed
```

### The user and the session

```haskell
getSession GotSession Failed   -- Maybe Session: kept by supabase-js, not checked with the server
getUser GotUser Failed         -- User, from the server (an error when signed out)

updateUser defaultUserAttributes { uaData = Just (object [ "name" .= ("Ada" :: MisoString) ]) } GotUser Failed
updateUser defaultUserAttributes { uaPassword = Just (Password newPassword) } GotUser Failed

resetPasswordForEmail (Email email) defaultResetPasswordOptions { rpoRedirectTo = Just "https://example.com/update-password" } ResetSent Failed

signOut defaultSignOutOptions Ignore Failed              -- this browser
signOut (SignOutOptions (Just Global)) Ignore Failed     -- every session of the user
```

---

## Realtime

`Supabase.Miso.Realtime` makes a channel a `Sub`: `channelSub` subscribes with its listeners, reports its state, and removes the channel when the component unmounts (or `stopSub`). A channel has one `channelSub`, with all its listeners: realtime-js takes them before it subscribes.

### Postgres changes

The table must be in the `supabase_realtime` publication, and row level security chooses the rows a user hears of:

```sql
alter publication supabase_realtime add table public.todos;
```

```haskell
import Supabase.Miso.Realtime

data Action = TodoChanged Change | ChannelChanged ChannelStatus | ...

app = (component model update_ view_)
  { subs =
      [ channelSub "todos" defaultChannelOptions
          [ OnPostgresChanges (postgresChanges "todos") TodoChanged ]
          ChannelChanged
      ]
  }

update_ (TodoChanged change) =
  case (changeEvent change, fromJSON (changeNew change)) of
    (InsertEvent, Success todo) -> modify (\m -> m { todos = todos m ++ [todo] })
    (UpdateEvent, Success todo) -> modify (newerTodo todo)
    (DeleteEvent, _) -> ...   -- changeOld has the primary key
    _ -> pure ()
```

A change can come after a later one: this client's own changes come back too, sometimes after the next change's answer. Applied as it comes, it undoes that change. The example app's todos have a `version` that a trigger adds one to at each update, and `newerTodo` (in `app/Main.hs`) replaces a todo only with a later version.

Only some changes, of some rows:

```haskell
OnPostgresChanges (postgresChanges "todos") { pgEvent = InsertEvent, pgFilter = Just "list_id=eq.7" } TodoAdded
```

`ChannelSubscribed` can come before the server hears the table's changes: an `OnSystem` listener hears its message (`extension` `"postgres_changes"`, `status` `"ok"`), after which a refetch misses nothing.

### Broadcast

Clients of a channel with the same name hear each other's broadcasts (and their own, with `chBroadcastSelf`):

```haskell
channelSub "room-1" defaultChannelOptions { chBroadcastSelf = True }
  [ OnBroadcast "cursor" GotCursor ]   -- Value -> Action
  ChannelChanged

-- on the subscribed channel
sendBroadcast "room-1" "cursor" (object [ "x" .= x, "y" .= y ]) Ignore Failed
```

### Presence

Each client tracks its state, and every client hears the state of all of them, by key:

```haskell
channelSub "lobby" defaultChannelOptions { chPresenceKey = Just userId }
  [ OnPresenceSync GotPresence ]   -- Map MisoString [Value] -> Action
  (\case
     ChannelSubscribed -> Track
     status -> ChannelChanged status)

update_ Track = track "lobby" (object [ "name" .= name ]) Ignore Failed
```

`OnPresenceJoin` and `OnPresenceLeave` hear a key's states come and go; `untrack` stops tracking.

---

## Edge Functions

### Invoke a function

`Supabase.Miso.Edge` calls an Edge Function, with the user's session, and decodes its answer (JSON, or text as a `String`):

```haskell
import Supabase.Miso.Edge

-- supabase.functions.invoke('hello', { body: { name: 'miso' } })
invoke "hello" (object [ "name" .= ("miso" :: MisoString) ]) Greeted Failed

-- Another method, headers, a region
invokeWith "report" defaultInvokeOptions { ivMethod = Just "GET", ivHeaders = [ ("x-report", "weekly") ] } GotReport Failed
```

A function that answers with an error status is an error with that `errStatus`, and what it answered in `errDetails`:

```haskell
update_ (Failed err)
  | errStatus err == Just 400 = io_ (consoleLog ("bad request: " <> fromMaybe "" (errDetails err)))
```

---

## Database

`Supabase.Miso.Database` builds a query as supabase-js chains it: a table (`from`) or a Postgres function (`rpc`), what to do (`select`, `insert`, `update`, `upsert`, `delete`), then filters and modifiers, joined with `&` (`Data.Function`). `runQuery` runs it and decodes what it answers. Its names are supabase-js's (`select` is also `Miso`'s, and `update` an app's), so import it qualified.

```haskell
import           Data.Function ((&))
import           Miso
import           Miso.JSON
import           Supabase.Miso.Core (SupabaseError (..))
import qualified Supabase.Miso.Database as DB

data Todo = Todo { todoId :: Int, todoTask :: MisoString, todoDone :: Bool }
  deriving (Eq, Show)

instance FromJSON Todo where
  parseJSON = withObject "Todo" $ \o ->
    Todo <$> o .: "id" <*> o .: "task" <*> o .: "is_complete"
```

### Select

```haskell
-- supabase.from('todos').select('*').eq('is_complete', false).order('inserted_at')
fetchTodos :: Effect parent props model Action
fetchTodos = DB.runQuery
  (DB.from "todos" & DB.select "*" & DB.eq "is_complete" False & DB.order "inserted_at" DB.Asc)
  GotTodos   -- [Todo] -> Action
  Failed     -- SupabaseError -> Action

-- A page of 20, newest first
page :: Int -> DB.Query
page n = DB.from "todos" & DB.select "*" & DB.order "inserted_at" DB.Desc & DB.range (20 * n) (20 * n + 19)

-- One row, as an object (an error, code PGRST116, when there is none, or more)
DB.from "todos" & DB.select "*" & DB.eq "id" todoId & DB.single

-- One row or none: Maybe Todo
DB.from "todos" & DB.select "*" & DB.eq "id" todoId & DB.maybeSingle

-- Related tables: PostgREST's embedding
DB.from "lists" & DB.select "name, todos(task, is_complete)"
```

### Insert, update, upsert and delete

They answer no rows, unless a `select` follows: then they answer the rows they wrote, with their ids and defaults.

```haskell
-- The new row: supabase.from('todos').insert({ task }).select().single()
addTodo :: MisoString -> Effect parent props model Action
addTodo task = DB.runQuery
  (DB.from "todos" & DB.insert (object [ "task" .= task ]) & DB.select "*" & DB.single)
  Added      -- Todo -> Action
  Failed

-- Rows: a list
DB.from "todos" & DB.insert [ object [ "task" .= t ] | t <- tasks ]

-- Set columns of the rows the filters choose; no answer needed
toggle :: Todo -> Effect parent props model Action
toggle todo = DB.runQuery_
  (DB.from "todos" & DB.update (object [ "is_complete" .= not (todoDone todo) ]) & DB.eq "id" (todoId todo))
  Toggled    -- Action
  Failed

-- Insert, or update the row with the primary key (or the columns of upOnConflict)
DB.from "todos" & DB.upsert (object [ "id" .= todoId todo, "task" .= todoTask todo ]) & DB.select "*" & DB.single
DB.from "profiles" & DB.upsertWith DB.defaultUpsertOptions { DB.upOnConflict = Just "username" } profile

-- Delete, and answer the rows deleted
DB.from "todos" & DB.delete & DB.eq "is_complete" True & DB.select "*"
```

Give `update` and `delete` a filter: without one they write every row row level security lets them.

### Filters

```haskell
DB.eq "is_complete" True            -- also neq, gt, gte, lt, lte
DB.like "task" "%milk%"             -- ilike ignores case
DB.is "deleted_at" Nothing          -- IS NULL; Just True, Just False
DB.in_ "id" [1, 2, 3 :: Int]        -- notIn
DB.contains "tags" ["urgent" :: MisoString]   -- containedBy, overlaps
DB.textSearch "fts" "milk & eggs"
DB.match (object [ "is_complete" .= False, "list_id" .= listId ])
DB.not_ "task" "is" Null            -- any of PostgREST's operators
DB.or_ "is_complete.eq.true,task.ilike.*milk*"
DB.filter_ "inserted_at" "gte" ("2026-01-01" :: MisoString)
```

### Counts

```haskell
-- Only the count: HEAD, no rows
countDone :: Effect parent props model Action
countDone = DB.runCount
  (DB.from "todos" & DB.selectWith DB.defaultFetchOptions { DB.foCount = Just DB.Exact, DB.foHead = Just True } "*" & DB.eq "is_complete" True)
  GotCount   -- Int -> Action
  Failed

-- The rows and the count of all of them (for a page: "21-40 of 132")
DB.runQueryCount
  (DB.from "todos" & DB.selectWith DB.defaultFetchOptions { DB.foCount = Just DB.Exact } "*" & DB.range 20 39)
  GotPage    -- [Todo] -> Maybe Int -> Action
  Failed
```

`Planned` and `Estimated` count with Postgres' statistics, for big tables.

### Postgres functions

```sql
create function todos_count(done boolean) returns bigint
  language sql stable security invoker set search_path = ''
  as $$ select count(*) from public.todos where is_complete = done $$;
```

```haskell
-- supabase.rpc('todos_count', { done: true })
DB.runQuery (DB.rpc "todos_count" (object [ "done" .= True ])) GotCount Failed

-- A function that returns rows can be filtered and modified as a select
DB.rpc "search_todos" (object [ "term" .= term ]) & DB.limit 10

-- Read-only, with GET
DB.rpcWith DB.defaultRpcOptions { DB.roGet = Just True } "todos_count" (object [ "done" .= True ])
```

### Errors

The error is a `SupabaseError`, with the Postgres code:

```haskell
update (Failed err) = case errCode err of
  Just "23505" -> io_ (consoleLog "that is there already")      -- unique violation
  Just "23514" -> io_ (consoleLog "a check constraint failed")
  Just "42501" -> io_ (consoleLog "row level security")
  Just "PGRST116" -> io_ (consoleLog "no row, or more than one")
  _ -> io_ (consoleError (errMessage err))
```

An answer that does not decode is an error too, with no code.
