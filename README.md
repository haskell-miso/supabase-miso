# ⚡ :ramen: supabase-miso

[![Made with Supabase](https://supabase.com/badge-made-with-supabase.svg)](https://supabase.com)
[![CI](https://github.com/haskell-miso/supabase-miso/actions/workflows/main.yml/badge.svg)](https://github.com/haskell-miso/supabase-miso/actions/workflows/main.yml)
[![Docs](https://img.shields.io/badge/docs-API-blue)](https://haskell-miso.github.io/supabase-miso/docs/)

A [Haskell](https://haskell.org) [miso](https://haskell-miso.org) client library for [Supabase](https://supabase.com): auth, the database (a query builder), Realtime, Storage and Edge Functions, from a miso app's `update`, with every error a `SupabaseError`. It runs in the browser, built with the [miso tool](https://github.com/haskell-miso/cli) ([MicroHs](https://github.com/augustss/MicroHs)), or with GHC's [JavaScript](https://ghc.gitlab.haskell.org/ghc/doc/users_guide/javascript.html) or [WebAssembly](https://ghc.gitlab.haskell.org/ghc/doc/users_guide/wasm.html) backend.

- **Website**: <https://haskell-miso.github.io/supabase-miso/>
- **API docs**: <https://haskell-miso.github.io/supabase-miso/docs/>
- **Changes**, and upgrading from 0.1.0.0: [CHANGELOG.md](CHANGELOG.md)
- **What it covers** of supabase-js: [API Coverage](#api-coverage). Contributions are welcome.

### Quick start

The miso tool's `supabase` template is a todo app on this library, with its local Supabase ([Docker](https://www.docker.com) and the [Supabase CLI](https://supabase.com/docs/guides/local-development)):

```bash
$ miso new my-app --template supabase
$ cd my-app
$ supabase start
$ miso dev --port 8000   # http://localhost:8000
```

### Usage

The library calls [supabase-js](https://github.com/supabase/supabase-js) through `globalThis.supabase`, a client the page makes before the app starts. Load supabase-js, and make the client, in the page's `index.html`, before the app's script:

```html
<script src="https://cdn.jsdelivr.net/npm/@supabase/supabase-js@2.120.1"></script>
<script>
  globalThis.supabase = supabase.createClient(
    "https://<project-ref>.supabase.co",
    "sb_publishable_..." // Project Settings > API Keys
  );
</script>
<script src="index.js"></script>
```

The publishable key is the one for browsers: [row level security](https://supabase.com/docs/guides/database/postgres/row-level-security) decides what it may read and write. The secret key must not be in a page. (A legacy `anon` key works too, until Supabase retires those keys.)

The library's glue, `js/supabase-miso.js`, is a `js-sources` of the library: the miso tool and GHC's JavaScript backend put it in the app. With GHC's WebAssembly backend, load it in the page too, before the app.

```haskell
-----------------------------------------------------------------------------
{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
-----------------------------------------------------------------------------
module Main (main) where
-----------------------------------------------------------------------------
import Miso
import Supabase.Miso.Auth
import Supabase.Miso.Core (SupabaseError (..))
-----------------------------------------------------------------------------
main :: IO ()
main = startApp defaultEvents app
-----------------------------------------------------------------------------
app :: App () Action
app = component () update (\() -> "...")
-----------------------------------------------------------------------------
data Action
  = SignUp SignUpEmail
  | SignedUp AuthData
  | Failed SupabaseError
-----------------------------------------------------------------------------
update :: Action -> Effect parent props model Action
update = \case
  SignUp form ->
    signUpEmail form SignedUp Failed
  SignedUp authData ->
    io_ (consoleLog ("signed up: " <> userEmail (adUser authData)))
  Failed err ->
    io_ (consoleError (errMessage err))
-----------------------------------------------------------------------------
```

### Errors

Every function takes a callback for its error, a `SupabaseError` (from `Supabase.Miso.Core`): its `errMessage`, and the `errCode`, `errStatus`, `errDetails` and `errHint` that supabase-js gives. An auth error has a code such as `invalid_credentials`, `email_not_confirmed` or `user_already_exists`, and the HTTP status; a database error has the Postgres code (`23505` for a duplicate key, `42501` for row level security), with details and a hint; a network error has only a message.

```haskell
signInWithPassword credentials SignedIn $ \err ->
  case errCode err of
    Just "invalid_credentials" -> WrongPassword
    Just "email_not_confirmed" -> ConfirmEmailFirst
    _ -> Failed (errMessage err)
```

A function this library does not have yet can be called with `callSupabase` and the steps from the client to it: `supabase.auth.getUser()` is `callSupabase [ Get "auth", method "getUser" () ]`.

### The database

`Supabase.Miso.Database` builds a query as supabase-js chains it, joined with `&`, and `runQuery` runs it, with the rows decoded (`FromJSON`):

```haskell
import qualified Supabase.Miso.Database as DB

-- supabase.from('todos').select('*').eq('is_complete', false).order('inserted_at')
DB.runQuery
  (DB.from "todos" & DB.select "*" & DB.eq "is_complete" False & DB.order "inserted_at" DB.Asc)
  GotTodos   -- [Todo] -> Action
  Failed     -- SupabaseError -> Action
```

### Realtime

A channel is a `Sub`: `channelSub` subscribes with its listeners, reports its state, and removes the channel when the component unmounts (or `stopSub` stops it).

```haskell
import Supabase.Miso.Realtime

app = (component model update view)
  { subs =
      [ channelSub "todos" defaultChannelOptions
          [ OnPostgresChanges (postgresChanges "todos") TodoChanged ]  -- Change -> Action
          ChannelChanged                                               -- ChannelStatus -> Action
      ]
  }
```

### Install

A miso project depends on it in its `miso.yml`, at a release's tag:

```yaml
dependencies:
  - miso
  - name: supabase-miso
    git: https://github.com/haskell-miso/supabase-miso
    rev: v0.2.0.0
```

With GHC, in `cabal.project`:

```cabal
source-repository-package
  type: git
  location: https://github.com/haskell-miso/supabase-miso
  tag: v0.2.0.0
```

### Build

```bash
$ cabal build   # GHC
$ miso build    # MicroHs, with the miso tool
```

### Docs

The API docs, at <https://haskell-miso.github.io/supabase-miso/docs/>, are built from the source by the miso tool:

```bash
$ miso docs     # docs/: open docs/index.html
```

They are part of the website (`site/`), which CI publishes from `master` to <https://haskell-miso.github.io/supabase-miso/>. Its page is a miso view, which a program for this machine renders to HTML (no JavaScript); `site/build.sh` makes the whole site, with the docs, in `site/public/` (it needs a C compiler, as `miso run` does):

```bash
$ site/build.sh
$ cd site && miso serve    # http://localhost:8000
```

### Example

`app/Main.hs` is a todo list kept in Supabase: sign in with a password, a magic link, GitHub or anonymously, then add, edit, check off and delete todos, which row level security keeps to their user, and see the changes made in another tab as they happen (Realtime). It uses the tests' local Supabase, which has the table:

```bash
$ (cd tests && supabase start)
$ miso dev            # http://localhost:8000
```

(GitHub needs a [GitHub OAuth app](https://supabase.com/docs/guides/auth/social-login/auth-github), and an `[auth.external.github]` section in `tests/supabase/config.toml` with its client ID and secret.) The `supabase` template of the [miso tool](https://github.com/haskell-miso/cli) is the same app, as a project of its own: `miso new my-app --template supabase`.

### Tests

`tests/` has integration tests, which run the library in a browser against a local Supabase ([Docker](https://www.docker.com) and the [Supabase CLI](https://supabase.com/docs/guides/local-development)): a miso app (`tests/app/Main.hs`) that depends on the library, and `tests/run.mjs`, which serves it, opens it in a headless Chrome, and prints the results.

```bash
$ cd tests
$ supabase start      # the schema is in tests/supabase/migrations
$ miso build
$ node run.mjs        # or: bun run.mjs
```

### API Coverage

#### Auth

- [x] [Create a new user](https://supabase.com/docs/reference/javascript/auth-signup)
- [x] [Listen to auth events](https://supabase.com/docs/reference/javascript/auth-onauthstatechange): `authStateSub`, a `Sub`, or `onAuthStateChange`
- [x] [Create an anonymous user](https://supabase.com/docs/reference/javascript/auth-signinanonymously)
- [x] [Sign in a user](https://supabase.com/docs/reference/javascript/auth-signinwithpassword): with an email or a phone
- [ ] [Sign in with ID Token](https://supabase.com/docs/reference/javascript/auth-signinwithidtoken)
- [x] [Sign in a user through OTP](https://supabase.com/docs/reference/javascript/auth-signinwithotp)
- [x] [Sign in a user through OAuth](https://supabase.com/docs/reference/javascript/auth-signinwithoauth)
- [ ] [Sign in a user through SSO](https://supabase.com/docs/reference/javascript/auth-signinwithsso)
- [ ] [Get user claims from verified JWT](https://supabase.com/docs/reference/javascript/auth-getclaims)
- [x] [Sign out a user](https://supabase.com/docs/reference/javascript/auth-signout)
- [x] [Send a password reset request](https://supabase.com/docs/reference/javascript/auth-resetpasswordforemail)
- [x] [Verify and log in through OTP](https://supabase.com/docs/reference/javascript/auth-verifyotp)
- [x] [Retrieve a session](https://supabase.com/docs/reference/javascript/auth-getsession)
- [ ] [Retrieve a new session](https://supabase.com/docs/reference/javascript/auth-refreshsession)
- [x] [Retrieve a user](https://supabase.com/docs/reference/javascript/auth-getuser)
- [x] [Update a user](https://supabase.com/docs/reference/javascript/auth-updateuser)
- [ ] [Retrieve identities linked to a user](https://supabase.com/docs/reference/javascript/auth-getuseridentities)
- [ ] [Link an identity to a user](https://supabase.com/docs/reference/javascript/auth-linkidentity)
- [ ] [Unlink an identity from a user](https://supabase.com/docs/reference/javascript/auth-unlinkidentity)
- [ ] [Send a password reauthentication nonce](https://supabase.com/docs/reference/javascript/auth-reauthentication)
- [x] [Resend an OTP](https://supabase.com/docs/reference/javascript/auth-resend)
- [ ] [Set the session data](https://supabase.com/docs/reference/javascript/auth-setsession)
- [ ] [Exchange an auth code for a session](https://supabase.com/docs/reference/javascript/auth-exchangecodeforsession)
- [ ] [Start auto-refresh session (non-browser)](https://supabase.com/docs/reference/javascript/auth-startautorefresh)
- [ ] [Stop auto-refresh session (non-browser)](https://supabase.com/docs/reference/javascript/auth-stopautorefresh)

#### Realtime

- [x] [Subscribe to channel](https://supabase.com/docs/reference/javascript/subscribe): `channelSub`, a `Sub`, with listeners of Postgres changes, broadcasts, presence and system messages
- [x] [Unsubscribe from a channel](https://supabase.com/docs/reference/javascript/removechannel): when the `Sub` stops
- [x] [Broadcast a message](https://supabase.com/docs/reference/javascript/broadcastmessage): `sendBroadcast`
- [x] Presence: `track`, `untrack`
- [ ] [Unsubscribe from all channels](https://supabase.com/docs/reference/javascript/removeallchannels)
- [ ] [Retrieve all channels](https://supabase.com/docs/reference/javascript/getchannels)

#### Edge

- [x] [Invoke a Supabase Edge Function](https://supabase.com/docs/reference/javascript/functions-invoke): `invoke`, `invokeWith`

#### Storage

- [x] [Create a bucket](https://supabase.com/docs/reference/javascript/storage-createbucket)
- [x] [Retrieve a bucket](https://supabase.com/docs/reference/javascript/storage-getbucket)
- [x] [List all buckets](https://supabase.com/docs/reference/javascript/storage-listbuckets)
- [x] [Update a bucket](https://supabase.com/docs/reference/javascript/storage-updatebucket)
- [x] [Delete a bucket](https://supabase.com/docs/reference/javascript/storage-deletebucket)
- [x] [Empty a bucket](https://supabase.com/docs/reference/javascript/storage-emptybucket)
- [x] [Upload a file](https://supabase.com/docs/reference/javascript/storage-from-upload)
- [x] [Download a file](https://supabase.com/docs/reference/javascript/storage-from-download)
- [x] [List all files in a bucket](https://supabase.com/docs/reference/javascript/storage-from-list)
- [x] [Replace an existing file](https://supabase.com/docs/reference/javascript/storage-from-update)
- [x] [Move an existing file](https://supabase.com/docs/reference/javascript/storage-from-move)
- [x] [Copy an existing file](https://supabase.com/docs/reference/javascript/storage-from-copy)
- [x] [Delete files in a bucket](https://supabase.com/docs/reference/javascript/storage-from-remove)
- [x] [Create a signed URL](https://supabase.com/docs/reference/javascript/storage-from-createsignedurl)
- [x] [Create signed URLs](https://supabase.com/docs/reference/javascript/storage-from-createsignedurls)
- [x] [Create signed upload URL](https://supabase.com/docs/reference/javascript/storage-from-createsigneduploadurl)
- [x] [Upload to a signed URL](https://supabase.com/docs/reference/javascript/storage-from-uploadtosignedurl)
- [x] [Retrieve public URL](https://supabase.com/docs/reference/javascript/storage-from-getpublicurl)

#### Database

- [x] [Fetch data](https://supabase.com/docs/reference/javascript/select)
- [x] [Insert data](https://supabase.com/docs/reference/javascript/insert)
- [x] [Update data](https://supabase.com/docs/reference/javascript/update)
- [x] [Upsert data](https://supabase.com/docs/reference/javascript/upsert)
- [x] [Delete data](https://supabase.com/docs/reference/javascript/delete)
- [x] [Call a Postgres function](https://supabase.com/docs/reference/javascript/rpc)
- [x] [Using filters](https://supabase.com/docs/reference/javascript/using-filters)
- [x] [Using modifiers](https://supabase.com/docs/reference/javascript/using-modifiers): `order`, `limit`, `range`, `single`, `maybeSingle`, and the rows written (`select` after a write)
- [x] Counts (`runQueryCount`, `runCount`)
