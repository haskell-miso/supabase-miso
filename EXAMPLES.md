# Supabase-Miso Examples

This document provides examples of how to use the database and authentication functions in `supabase-miso`.

## Table of Contents

### Authentication

- [Sign In with Password](#sign-in-with-password)
- [Sign Out](#sign-out)
- [Reset Password](#reset-password)
- [Listen to Auth State Changes](#listen-to-auth-state-changes)

### Database

- [Select](#select)
- [Insert, update, upsert and delete](#insert-update-upsert-and-delete)
- [Filters](#filters)
- [Counts](#counts)
- [Postgres functions](#postgres-functions)
- [Errors](#errors)

---

## Authentication

### Sign In with Password

The `signInWithPassword` function allows users to sign in with their email and password.

```haskell
import Supabase.Miso.Auth
import Data.Aeson (Value)

-- Define your action types
data Action
  = SignInSuccess AuthResponse
  | SignInError MisoString
  | NoOp

-- Sign in a user
signInUser :: Email -> MisoString -> Effect parent model Action
signInUser userEmail password = signInWithPassword
  (SignInCredentials userEmail (Password password))
  SignInSuccess
  SignInError

-- Example usage in your update function
update' :: Action -> Model -> Effect parent Model Action
update' action model = case action of
  SignInSuccess authResponse ->
    model <# do
      Console.log "User signed in successfully!"
      Console.log (show $ arData authResponse)
      pure NoOp

  SignInError err ->
    model <# do
      Console.error ("Sign in failed: " <> err)
      pure NoOp

  _ -> noEff model
```

### Sign Out

The `signOut` function signs out the current user.

```haskell
-- Sign out the current user (global scope - all sessions)
signOutUser :: Effect parent model Action
signOutUser = signOut
  defaultSignOutOptions
  SignOutSuccess
  SignOutError

-- Sign out only the current session
signOutCurrentSession :: Effect parent model Action
signOutCurrentSession = signOut
  (SignOutOptions (Just Local))
  SignOutSuccess
  SignOutError

-- Sign out all other sessions except the current one
signOutOtherSessions :: Effect parent model Action
signOutOtherSessions = signOut
  (SignOutOptions (Just Others))
  SignOutSuccess
  SignOutError

-- Action handlers
data Action
  = SignOutSuccess Value
  | SignOutError MisoString
  | NoOp

update' :: Action -> Model -> Effect parent Model Action
update' action model = case action of
  SignOutSuccess _ ->
    model <# do
      Console.log "User signed out successfully!"
      pure NoOp

  SignOutError err ->
    model <# do
      Console.error ("Sign out failed: " <> err)
      pure NoOp

  _ -> noEff model
```

### Reset Password

The `resetPasswordForEmail` function sends a password reset email to the user.

```haskell
-- Send a password reset email
resetUserPassword :: Email -> Effect parent model Action
resetUserPassword userEmail = resetPasswordForEmail
  userEmail
  (ResetPasswordOptions
    (Just "https://myapp.com/update-password")  -- Redirect URL
    Nothing)                                      -- Captcha token
  ResetPasswordSuccess
  ResetPasswordError

-- With all options
resetUserPasswordWithCaptcha :: Email -> MisoString -> Effect parent model Action
resetUserPasswordWithCaptcha userEmail captchaToken = resetPasswordForEmail
  userEmail
  (ResetPasswordOptions
    (Just "https://myapp.com/update-password")
    (Just captchaToken))
  ResetPasswordSuccess
  ResetPasswordError

-- Action handlers
data Action
  = ResetPasswordSuccess Value
  | ResetPasswordError MisoString
  | NoOp

update' :: Action -> Model -> Effect parent Model Action
update' action model = case action of
  ResetPasswordSuccess _ ->
    model <# do
      Console.log "Password reset email sent!"
      pure NoOp

  ResetPasswordError err ->
    model <# do
      Console.error ("Failed to send reset email: " <> err)
      pure NoOp

  _ -> noEff model
```

### Listen to Auth State Changes

The `onAuthStateChange` function allows you to listen for authentication state changes across your application.

```haskell
import Supabase.Miso.Auth

-- Define your model to store the subscription
data Model = Model
  { modelAuthSubscription :: Maybe Subscription
  , modelCurrentUser :: Maybe User
  , modelSession :: Maybe Session
  }

-- Define action types
data Action
  = InitAuthListener
  | AuthStateChanged AuthChangeEvent (Maybe Session)
  | AuthListenerRegistered Subscription
  | AuthListenerError MisoString
  | CleanupAuthListener
  | NoOp

-- Initialize the auth state listener
initAuthListener :: Effect parent Model Action
initAuthListener = onAuthStateChange
  AuthStateChanged           -- Callback for auth state changes
  AuthListenerRegistered     -- Success callback with subscription
  AuthListenerError          -- Error callback

-- Update function to handle auth events
update' :: Action -> Model -> Effect parent Model Action
update' action model = case action of
  InitAuthListener ->
    model <# initAuthListener

  AuthStateChanged event maybeSession ->
    let updatedModel = model
          { modelSession = maybeSession
          , modelCurrentUser = maybeSession >>= sessionUser
          }
    in case event of
      InitialSession ->
        updatedModel <# do
          Console.log "Initial session loaded"
          pure NoOp

      SignedIn ->
        updatedModel <# do
          Console.log "User signed in!"
          pure NoOp

      SignedOut ->
        updatedModel { modelCurrentUser = Nothing, modelSession = Nothing } <# do
          Console.log "User signed out"
          pure NoOp

      PasswordRecovery ->
        updatedModel <# do
          Console.log "Password recovery initiated"
          pure NoOp

      TokenRefreshed ->
        updatedModel <# do
          Console.log "Auth token refreshed"
          pure NoOp

      UserUpdated ->
        updatedModel <# do
          Console.log "User profile updated"
          pure NoOp

      UnknownAuthEvent eventName ->
        updatedModel <# do
          Console.log ("Unknown auth event: " <> eventName)
          pure NoOp

  AuthListenerRegistered subscription ->
    model { modelAuthSubscription = Just subscription } <# do
      Console.log "Auth state listener registered"
      pure NoOp

  AuthListenerError err ->
    model <# do
      Console.error ("Auth listener error: " <> err)
      pure NoOp

  CleanupAuthListener ->
    case modelAuthSubscription model of
      Just sub -> model { modelAuthSubscription = Nothing } <# do
        subUnsubscribe sub  -- Unsubscribe from auth changes
        Console.log "Auth listener cleaned up"
        pure NoOp
      Nothing -> noEff model

  _ -> noEff model

-- In your initialModel
initialModel :: Model
initialModel = Model
  { modelAuthSubscription = Nothing
  , modelCurrentUser = Nothing
  , modelSession = Nothing
  }

-- Don't forget to cleanup when your app unmounts
-- You can call CleanupAuthListener in your cleanup logic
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
