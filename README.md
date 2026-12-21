<div align="center">

<picture>
  <source media="(prefers-color-scheme: dark)" srcset=".github/readme/hero-dark.svg">
  <img alt="supabase-miso: a miso library for Supabase. Every call is an effect. Every answer is an action. Its modules: Auth, Database, Realtime, Storage and Edge." src=".github/readme/hero-light.svg">
</picture>

<br>
<br>

[![CI](https://img.shields.io/github/actions/workflow/status/haskell-miso/supabase-miso/main.yml?branch=master&style=flat-square&labelColor=16140f&label=CI&logo=githubactions&logoColor=white)](https://github.com/haskell-miso/supabase-miso/actions/workflows/main.yml)
[![Release](https://img.shields.io/github/v/release/haskell-miso/supabase-miso?style=flat-square&labelColor=16140f&color=e8890c&label=release)](https://github.com/haskell-miso/supabase-miso/releases/latest)
[![supabase-js 2.120.1](https://img.shields.io/badge/supabase--js-2.120.1-e8890c?style=flat-square&labelColor=16140f&logo=supabase&logoColor=white)](https://github.com/supabase/supabase-js/releases/tag/v2.120.1)
[![For miso](https://img.shields.io/badge/for-miso-e8890c?style=flat-square&labelColor=16140f&logo=data%3Aimage%2Fsvg%2Bxml%3Bbase64%2CPHN2ZyB4bWxucz0iaHR0cDovL3d3dy53My5vcmcvMjAwMC9zdmciIHZpZXdCb3g9IjAgMCAyNCAyNCI%2BPGRlZnM%2BPGxpbmVhckdyYWRpZW50IGlkPSJnIiB4MT0iMCIgeTE9IjAiIHgyPSIxIiB5Mj0iMSI%2BPHN0b3Agb2Zmc2V0PSIwIiBzdG9wLWNvbG9yPSIjZmZiODRhIi8%2BPHN0b3Agb2Zmc2V0PSIuNTUiIHN0b3AtY29sb3I9IiNmMDhhMjQiLz48c3RvcCBvZmZzZXQ9IjEiIHN0b3AtY29sb3I9IiNlMjUzMWYiLz48L2xpbmVhckdyYWRpZW50PjwvZGVmcz48cG9seWdvbiBwb2ludHM9IjAuOTMsMjEuNjUgNi4zNywyMS42NSAxMi4yNSwxMy42IDkuMywxMC4xIiBmaWxsPSJub25lIiBzdHJva2U9InVybCgjZykiIHN0cm9rZS13aWR0aD0iMS4xIi8%2BPHBvbHlnb24gcG9pbnRzPSIxLjUsMiA3LjgsMiAyMi41LDIyIDE2LjIsMjIiIGZpbGw9InVybCgjZykiLz48L3N2Zz4%3D)](https://github.com/dmjio/miso)
[![Builds with MicroHs](https://img.shields.io/badge/builds%20with-MicroHs-e8890c?style=flat-square&labelColor=16140f&logo=haskell&logoColor=white)](https://github.com/augustss/MicroHs)
[![BSD-3-Clause](https://img.shields.io/badge/license-BSD--3--Clause-e8890c?style=flat-square&labelColor=16140f)](LICENSE)

**[Website](https://supabase.haskell-miso.org)** &nbsp;·&nbsp;
**[API docs](https://supabase.haskell-miso.org/docs/)** &nbsp;·&nbsp;
**[Changelog](CHANGELOG.md)** &nbsp;·&nbsp;
**[Template](#quick-start)** &nbsp;·&nbsp;
**[miso](https://github.com/dmjio/miso)** &nbsp;·&nbsp;
**[Discord](https://discord.gg/QVDtfYNSxq)** &nbsp;·&nbsp;
**[Matrix](https://matrix.to/#/#haskell-miso:matrix.org)**

<br>

<picture>
  <source media="(prefers-color-scheme: dark)" srcset=".github/readme/screenshot-dark.png">
  <img alt="The example app, a todo list kept in Supabase, in a browser window and on a phone: signed in anonymously, live, with two of four todos checked off" src=".github/readme/screenshot-light.png">
</picture>

</div>

<br>

**supabase-miso** is a [Supabase](https://supabase.com) client for
[miso](https://github.com/dmjio/miso) 🍜 apps, in [Haskell](https://haskell.org).
Sign users in, query Postgres, hear changes as they happen, store files and call
Edge Functions, all from your app's `update`. It drives
[supabase-js](https://github.com/supabase/supabase-js) 2.120.1, the client the
page loads, and builds with [MicroHs](https://github.com/augustss/MicroHs)
(through the [miso tool](https://github.com/haskell-miso/cli)) or with GHC's
[JavaScript](https://ghc.gitlab.haskell.org/ghc/doc/users_guide/javascript.html)
and [WebAssembly](https://ghc.gitlab.haskell.org/ghc/doc/users_guide/wasm.html)
backends.

Above is the [example app](#the-example-app): a todo list kept in Supabase, open
on a laptop and a phone, where a change on one shows up on the other as it
happens. The miso tool makes it for you as a new project:
`miso new my-app --template supabase`.

## Highlights

<table>
<tr>
<td width="33%" valign="top">
<img src=".github/readme/icons/effect.svg" width="30" height="30" alt=""><br>
<b>Calls are effects</b><br>
Every function is an <code>Effect</code> for <code>update</code>. It takes two actions, one for the answer and one for a <code>SupabaseError</code>, and the answer comes back through <code>update</code> like any other action.
</td>
<td width="33%" valign="top">
<img src=".github/readme/icons/database.svg" width="30" height="30" alt=""><br>
<b>A query builder</b><br>
<code>DB.from "todos" &amp; DB.select "*" &amp; DB.eq "is_complete" False</code> is supabase-js's chain, step for step. Rows decode with <code>FromJSON</code>, and <code>runCount</code> answers a count.
</td>
<td width="33%" valign="top">
<img src=".github/readme/icons/live.svg" width="30" height="30" alt=""><br>
<b>Subscriptions</b><br>
<code>authStateSub</code> hears sign-ins and sign-outs, and <code>channelSub</code> a Realtime channel: Postgres changes, broadcasts and presence. Both are <code>Sub</code>s, so they stop, and clean up, with their component.
</td>
</tr>
<tr>
<td width="33%" valign="top">
<img src=".github/readme/icons/shield.svg" width="30" height="30" alt=""><br>
<b>Errors are values</b><br>
A <code>SupabaseError</code> has the message, and the code, HTTP status, details and hint when supabase-js gives them. The JavaScript glue never throws, so a failed call can't stop the app.
</td>
<td width="33%" valign="top">
<img src=".github/readme/icons/layers.svg" width="30" height="30" alt=""><br>
<b>Three compilers</b><br>
MicroHs, through the miso tool, and GHC's JavaScript and WebAssembly backends. CI builds the library with GHC and MicroHs, and the <a href="https://supabase.haskell-miso.org">website</a> with MicroHs.
</td>
<td width="33%" valign="top">
<img src=".github/readme/icons/terminal.svg" width="30" height="30" alt=""><br>
<b>Tested against Supabase</b><br>
CI starts a local Supabase and runs 126 tests in headless Chrome, at least one for every function, on the library built with MicroHs and with GHC's WebAssembly backend: each kind of sign-in, MFA and passkeys; queries under row level security; Storage; Realtime; and Edge Functions.
</td>
</tr>
</table>

## Side by side

The same query in supabase-js and in supabase-miso, and where its answer goes:

<table>
<tr>
<th width="50%">supabase-js</th>
<th width="50%">supabase-miso</th>
</tr>
<tr>
<td valign="top">

```js
const { data, error } = await supabase
  .from('todos')
  .select('*')
  .eq('is_complete', false)
  .order('inserted_at')
```

</td>
<td valign="top">

```haskell
DB.runQuery
  ( DB.from "todos"
  & DB.select "*"
  & DB.eq "is_complete" False
  & DB.order "inserted_at" DB.Asc )
  GotTodos  -- [Todo] -> Action
  Failed    -- SupabaseError -> Action
```

</td>
</tr>
</table>

## Modules

| Module | supabase-js | What it does | Covered |
|---|---|---|---|
| [`Supabase.Miso.Auth`](https://supabase.haskell-miso.org/docs/#Supabase.Miso.Auth) | `supabase.auth` | Sign-ups and sign-ins (password, magic link, one-time password, OAuth, ID token, SSO, Web3, passkey, anonymous), sessions, users and their identities, MFA, and the OAuth server's consent; auth events as a `Sub` | [49 of 49](#api-coverage) |
| [`Supabase.Miso.Database`](https://supabase.haskell-miso.org/docs/#Supabase.Miso.Database) | `supabase.from`, `supabase.rpc` | Queries, filters and modifiers, joined with `&`; rows decode with `FromJSON` | [54 of 54](#api-coverage) |
| [`Supabase.Miso.Realtime`](https://supabase.haskell-miso.org/docs/#Supabase.Miso.Realtime) | `supabase.channel` | A channel as a `Sub`: Postgres changes, broadcast and presence; broadcasts over HTTP | [13 of 13](#api-coverage) |
| [`Supabase.Miso.Storage`](https://supabase.haskell-miso.org/docs/#Supabase.Miso.Storage) | `supabase.storage` | Buckets, uploads, downloads, file info, and signed and public URLs | [20 of 21](#api-coverage) |
| [`Supabase.Miso.Edge`](https://supabase.haskell-miso.org/docs/#Supabase.Miso.Edge) | `supabase.functions` | Calls to Edge Functions | [2 of 2](#api-coverage) |
| [`Supabase.Miso.Core`](https://supabase.haskell-miso.org/docs/#Supabase.Miso.Core) | | `SupabaseError`, and `callSupabase` for whatever the others don't wrap yet | |

## Quick start

The miso tool's `supabase` template is the example app as a project of its own,
with its local Supabase ([Docker](https://www.docker.com) and the
[Supabase CLI](https://supabase.com/docs/guides/local-development)):

```bash
$ miso new my-app --template supabase
$ cd my-app
$ supabase start
$ miso dev --port 8000   # http://localhost:8000
```

## Install

A miso project depends on it in its `miso.yml`, at a release's tag:

```yaml
dependencies:
  - miso
  - name: supabase-miso
    git: https://github.com/haskell-miso/supabase-miso
    rev: v0.3.0.0
```

With GHC, in `cabal.project`:

```cabal
source-repository-package
  type: git
  location: https://github.com/haskell-miso/supabase-miso
  tag: v0.3.0.0
```

The library calls supabase-js through `globalThis.supabase`, a client the page
makes before the app starts. Load supabase-js, and make the client, in the
page's `index.html`, before the app's script:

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

The publishable key is the one for browsers:
[row level security](https://supabase.com/docs/guides/database/postgres/row-level-security)
decides what it may read and write. The secret key must not be in a page. (A
legacy `anon` key works too, until Supabase retires those keys.)

The library's glue, `js/supabase-miso.js`, is a `js-sources` of the library: the
miso tool and GHC's JavaScript backend put it in the app. GHC's WebAssembly
backend has no `js-sources`, so there the library evaluates the glue itself the
first time it is called, as miso does its own JavaScript.

## Usage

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
update :: Action -> Effect context props model Action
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

Every function takes a callback for its error, a `SupabaseError` (from
`Supabase.Miso.Core`): its `errMessage`, and the `errCode`, `errStatus`,
`errDetails` and `errHint` that supabase-js gives. An auth error has a code such
as `invalid_credentials`, `email_not_confirmed` or `user_already_exists`, and
the HTTP status; a database error has the Postgres code (`23505` for a duplicate
key, `42501` for row level security), with details and a hint; a network error
has only a message.

```haskell
signInWithPassword credentials SignedIn $ \err ->
  case errCode err of
    Just "invalid_credentials" -> WrongPassword
    Just "email_not_confirmed" -> ConfirmEmailFirst
    _ -> Failed (errMessage err)
```

### Realtime

A channel is a `Sub`: `channelSub` subscribes with its listeners, reports its
state, and removes the channel when the component unmounts (or `stopSub` stops
it).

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

### What isn't wrapped yet

A supabase-js function this library doesn't have yet can be called with
`callSupabase` and the steps from the client to it:
`supabase.auth.getUser()` is `callSupabase [ Get "auth", method "getUser" () ]`.

## The example app

`app/Main.hs` is a todo list kept in Supabase: sign in with a password, a magic
link, GitHub or anonymously, then add, edit, check off and delete todos, which
row level security keeps to their user, and see the changes made in another tab
as they happen (Realtime). It uses the tests' local Supabase, which has the
table:

```bash
$ (cd tests && supabase start)
$ miso dev            # http://localhost:8000
```

GitHub needs a [GitHub OAuth app](https://supabase.com/docs/guides/auth/social-login/auth-github),
and an `[auth.external.github]` section in `tests/supabase/config.toml` with its
client ID and secret. The `supabase` template of the
[miso tool](https://github.com/haskell-miso/cli) is the same app, as a project
of its own: `miso new my-app --template supabase`.

## Tests

`tests/` has the integration tests, which run the library in a browser against
a local Supabase ([Docker](https://www.docker.com) and the
[Supabase CLI](https://supabase.com/docs/guides/local-development)): a miso app
(`tests/app/Main.hs`) that depends on the library, and `tests/run.mjs`, which
serves it, opens it in a headless Chrome, and prints the results.

```bash
$ cd tests
$ supabase start      # the schema is in tests/supabase/migrations
$ miso build
$ node run.mjs        # or: bun run.mjs
```

CI runs them on the tests app built with GHC's WebAssembly backend too, which
`tests/ghc/build.sh` builds into `tests/public-ghc/` (in the `wasm` dev shell):

```bash
$ nix develop .#wasm --command tests/ghc/build.sh
$ cd tests && PUBLIC_DIR=public-ghc node run.mjs
```

## Build, docs and the website

```bash
$ cabal build   # GHC
$ miso build    # MicroHs, with the miso tool
$ miso docs     # the API docs, in docs/: open docs/index.html
```

The [website](https://supabase.haskell-miso.org) (`site/`) is published from
`master` by CI, with the [API docs](https://supabase.haskell-miso.org/docs/) in
`docs/`. Its page is a miso view, which a program for this machine renders to
HTML (no JavaScript). `site/build.sh` makes the whole site in `site/public/`
(it needs a C compiler, as `miso run` does):

```bash
$ site/build.sh
$ cd site && miso serve    # http://localhost:8000
```

The README's images are in `.github/readme/`.

## API coverage

What the library wraps of [supabase-js](https://supabase.com/docs/reference/javascript/introduction)
2.120.1, method by method. Each links to Supabase's reference, and a covered
method names the functions that wrap it. Pull requests for the rest are welcome;
until then, `callSupabase` reaches any of them.

<details>
<summary><b>Auth</b> &nbsp;<code>supabase.auth</code> &nbsp;49 of 49</summary>

- [x] [`signUp`](https://supabase.com/docs/reference/javascript/auth-signup): `signUpEmail`, `signUpPhone`
- [x] [`signInWithPassword`](https://supabase.com/docs/reference/javascript/auth-signinwithpassword): `signInWithPassword`, `signInWithPhonePassword`
- [x] [`signInWithOtp`](https://supabase.com/docs/reference/javascript/auth-signinwithotp): `signInWithOtp` (a magic link, or a one-time password by email or SMS)
- [x] [`verifyOtp`](https://supabase.com/docs/reference/javascript/auth-verifyotp): `verifyOtp`
- [x] [`resend`](https://supabase.com/docs/reference/javascript/auth-resend): `resend`
- [x] [`signInWithOAuth`](https://supabase.com/docs/reference/javascript/auth-signinwithoauth): `signInWithOAuth`
- [x] [`signInAnonymously`](https://supabase.com/docs/reference/javascript/auth-signinanonymously): `signInAnonymously`
- [x] [`signOut`](https://supabase.com/docs/reference/javascript/auth-signout): `signOut`
- [x] [`getSession`](https://supabase.com/docs/reference/javascript/auth-getsession): `getSession`
- [x] [`getUser`](https://supabase.com/docs/reference/javascript/auth-getuser): `getUser`
- [x] [`updateUser`](https://supabase.com/docs/reference/javascript/auth-updateuser): `updateUser`
- [x] [`resetPasswordForEmail`](https://supabase.com/docs/reference/javascript/auth-resetpasswordforemail): `resetPasswordForEmail`
- [x] [`onAuthStateChange`](https://supabase.com/docs/reference/javascript/auth-onauthstatechange): `authStateSub` (a `Sub`), `onAuthStateChange`
- [x] [`signInWithIdToken`](https://supabase.com/docs/reference/javascript/auth-signinwithidtoken): `signInWithIdToken`
- [x] [`signInWithSSO`](https://supabase.com/docs/reference/javascript/auth-signinwithsso): `signInWithSSO`
- [x] [`signInWithWeb3`](https://supabase.com/docs/reference/javascript/auth-signinwithweb3): `signInWithWeb3` (Solana or Ethereum)
- [x] [`signInWithPasskey`](https://supabase.com/docs/reference/javascript/auth-signinwithpasskey): `signInWithPasskey`
- [x] [`registerPasskey`](https://supabase.com/docs/reference/javascript/auth-registerpasskey): `registerPasskey`
- [x] [`getClaims`](https://supabase.com/docs/reference/javascript/auth-getclaims): `getClaims`
- [x] [`refreshSession`](https://supabase.com/docs/reference/javascript/auth-refreshsession): `refreshSession`
- [x] [`setSession`](https://supabase.com/docs/reference/javascript/auth-setsession): `setSession`
- [x] [`exchangeCodeForSession`](https://supabase.com/docs/reference/javascript/auth-exchangecodeforsession): `exchangeCodeForSession`
- [x] [`getUserIdentities`](https://supabase.com/docs/reference/javascript/auth-getuseridentities): `getUserIdentities`
- [x] [`linkIdentity`](https://supabase.com/docs/reference/javascript/auth-linkidentity): `linkIdentity`, `linkIdentityWithIdToken`
- [x] [`unlinkIdentity`](https://supabase.com/docs/reference/javascript/auth-unlinkidentity): `unlinkIdentity`
- [x] [`reauthenticate`](https://supabase.com/docs/reference/javascript/auth-reauthenticate): `reauthenticate`
- [x] [`initialize`](https://supabase.com/docs/reference/javascript/auth-initialize): `initialize`
- [x] [`startAutoRefresh`](https://supabase.com/docs/reference/javascript/auth-startautorefresh): `startAutoRefresh`
- [x] [`stopAutoRefresh`](https://supabase.com/docs/reference/javascript/auth-stopautorefresh): `stopAutoRefresh`
- [x] [`dispose`](https://supabase.com/docs/reference/javascript/auth-dispose): `dispose`

**MFA**

- [x] [`enroll`](https://supabase.com/docs/reference/javascript/auth-mfa-enroll): `mfaEnroll`
- [x] [`challenge`](https://supabase.com/docs/reference/javascript/auth-mfa-challenge): `mfaChallenge`
- [x] [`verify`](https://supabase.com/docs/reference/javascript/auth-mfa-verify): `mfaVerify`
- [x] [`challengeAndVerify`](https://supabase.com/docs/reference/javascript/auth-mfa-challengeandverify): `mfaChallengeAndVerify`
- [x] [`unenroll`](https://supabase.com/docs/reference/javascript/auth-mfa-unenroll): `mfaUnenroll`
- [x] [`getAuthenticatorAssuranceLevel`](https://supabase.com/docs/reference/javascript/auth-mfa-getauthenticatorassurancelevel): `mfaGetAuthenticatorAssuranceLevel`
- [x] [`listFactors`](https://supabase.com/docs/reference/javascript/auth-mfa-listfactors): `mfaListFactors`

**Passkeys**

- [x] [`list`](https://supabase.com/docs/reference/javascript/auth-passkey-list): `passkeyList`
- [x] [`update`](https://supabase.com/docs/reference/javascript/auth-passkey-update): `passkeyUpdate`
- [x] [`delete`](https://supabase.com/docs/reference/javascript/auth-passkey-delete): `passkeyDelete`
- [x] [`startRegistration`](https://supabase.com/docs/reference/javascript/auth-passkey-startregistration): `passkeyStartRegistration`
- [x] [`verifyRegistration`](https://supabase.com/docs/reference/javascript/auth-passkey-verifyregistration): `passkeyVerifyRegistration`
- [x] [`startAuthentication`](https://supabase.com/docs/reference/javascript/auth-passkey-startauthentication): `passkeyStartAuthentication`
- [x] [`verifyAuthentication`](https://supabase.com/docs/reference/javascript/auth-passkey-verifyauthentication): `passkeyVerifyAuthentication`

**OAuth server**

- [x] [`getAuthorizationDetails`](https://supabase.com/docs/reference/javascript/oauth-server-getauthorizationdetails): `oauthGetAuthorizationDetails`
- [x] [`approveAuthorization`](https://supabase.com/docs/reference/javascript/oauth-server-approveauthorization): `oauthApproveAuthorization`
- [x] [`denyAuthorization`](https://supabase.com/docs/reference/javascript/oauth-server-denyauthorization): `oauthDenyAuthorization`
- [x] [`listGrants`](https://supabase.com/docs/reference/javascript/oauth-server-listgrants): `oauthListGrants`
- [x] [`revokeGrant`](https://supabase.com/docs/reference/javascript/oauth-server-revokegrant): `oauthRevokeGrant`

`supabase.auth.admin` is left out on purpose: it needs the secret key, which a page must never have.

</details>

<details>
<summary><b>Database</b> &nbsp;<code>supabase.from</code> &nbsp;54 of 54</summary>

**Queries**

- [x] [`select`](https://supabase.com/docs/reference/javascript/select): `from`, `select`, `selectWith`; a count with `runQueryCount` or `runCount`
- [x] [`insert`](https://supabase.com/docs/reference/javascript/insert): `insert`, `insertWith`
- [x] [`update`](https://supabase.com/docs/reference/javascript/update): `update`, `updateWith`
- [x] [`upsert`](https://supabase.com/docs/reference/javascript/upsert): `upsert`, `upsertWith`
- [x] [`delete`](https://supabase.com/docs/reference/javascript/delete): `delete`, `deleteWith`
- [x] [`rpc`](https://supabase.com/docs/reference/javascript/rpc): `rpc`, `rpcWith`
- [x] [`schema`](https://supabase.com/docs/reference/javascript/schema): `schema`
- [x] [`getOpenApiSpec`](https://supabase.com/docs/reference/javascript/getopenapispec): `getOpenApiSpec`

**Filters**

- [x] [`eq`](https://supabase.com/docs/reference/javascript/using-filters-eq): `eq`
- [x] [`neq`](https://supabase.com/docs/reference/javascript/using-filters-neq): `neq`
- [x] [`gt`](https://supabase.com/docs/reference/javascript/using-filters-gt): `gt`
- [x] [`gte`](https://supabase.com/docs/reference/javascript/using-filters-gte): `gte`
- [x] [`lt`](https://supabase.com/docs/reference/javascript/using-filters-lt): `lt`
- [x] [`lte`](https://supabase.com/docs/reference/javascript/using-filters-lte): `lte`
- [x] [`like`](https://supabase.com/docs/reference/javascript/using-filters-like): `like`
- [x] [`ilike`](https://supabase.com/docs/reference/javascript/using-filters-ilike): `ilike`
- [x] [`is`](https://supabase.com/docs/reference/javascript/using-filters-is): `is`
- [x] [`in`](https://supabase.com/docs/reference/javascript/using-filters-in): `in_`
- [x] `notIn`: `notIn`
- [x] [`contains`](https://supabase.com/docs/reference/javascript/using-filters-contains): `contains`
- [x] [`containedBy`](https://supabase.com/docs/reference/javascript/using-filters-containedby): `containedBy`
- [x] [`overlaps`](https://supabase.com/docs/reference/javascript/using-filters-overlaps): `overlaps`
- [x] [`textSearch`](https://supabase.com/docs/reference/javascript/using-filters-textsearch): `textSearch`
- [x] [`match`](https://supabase.com/docs/reference/javascript/using-filters-match): `match`
- [x] [`not`](https://supabase.com/docs/reference/javascript/using-filters-not): `not_`
- [x] [`or`](https://supabase.com/docs/reference/javascript/using-filters-or): `or_`
- [x] [`filter`](https://supabase.com/docs/reference/javascript/using-filters-filter): `filter_` (any PostgREST operator, so it reaches the filters below too)
- [x] [`likeAllOf`](https://supabase.com/docs/reference/javascript/using-filters-likeallof): `likeAllOf`
- [x] [`likeAnyOf`](https://supabase.com/docs/reference/javascript/using-filters-likeanyof): `likeAnyOf`
- [x] [`ilikeAllOf`](https://supabase.com/docs/reference/javascript/using-filters-ilikeallof): `ilikeAllOf`
- [x] [`ilikeAnyOf`](https://supabase.com/docs/reference/javascript/using-filters-ilikeanyof): `ilikeAnyOf`
- [x] `isDistinct`: `isDistinct`
- [x] `regexMatch`: `regexMatch`
- [x] `regexIMatch`: `regexIMatch`
- [x] [`rangeGt`](https://supabase.com/docs/reference/javascript/using-filters-rangegt): `rangeGt`
- [x] [`rangeGte`](https://supabase.com/docs/reference/javascript/using-filters-rangegte): `rangeGte`
- [x] [`rangeLt`](https://supabase.com/docs/reference/javascript/using-filters-rangelt): `rangeLt`
- [x] [`rangeLte`](https://supabase.com/docs/reference/javascript/using-filters-rangelte): `rangeLte`
- [x] [`rangeAdjacent`](https://supabase.com/docs/reference/javascript/using-filters-rangeadjacent): `rangeAdjacent`

**Modifiers**

- [x] [`select`](https://supabase.com/docs/reference/javascript/using-modifiers-select): `select`, after a write (the rows written)
- [x] [`order`](https://supabase.com/docs/reference/javascript/using-modifiers-order): `order`, `orderWith` (where the nulls go, or a referenced table)
- [x] [`limit`](https://supabase.com/docs/reference/javascript/using-modifiers-limit): `limit`, `limitIn` (a referenced table)
- [x] [`range`](https://supabase.com/docs/reference/javascript/using-modifiers-range): `range`, `rangeIn` (a referenced table)
- [x] [`single`](https://supabase.com/docs/reference/javascript/using-modifiers-single): `single`
- [x] [`maybeSingle`](https://supabase.com/docs/reference/javascript/using-modifiers-maybesingle): `maybeSingle`
- [x] [`abortSignal`](https://supabase.com/docs/reference/javascript/using-modifiers-abortsignal): `abortSignal`, with `timeoutSignal` or an `AbortController`
- [x] [`csv`](https://supabase.com/docs/reference/javascript/using-modifiers-csv): `csv`
- [x] [`geojson`](https://supabase.com/docs/reference/javascript/using-modifiers-geojson): `geojson`
- [x] [`explain`](https://supabase.com/docs/reference/javascript/using-modifiers-explain): `explain`
- [x] [`rollback`](https://supabase.com/docs/reference/javascript/using-modifiers-rollback): `rollback`
- [x] [`maxAffected`](https://supabase.com/docs/reference/javascript/using-modifiers-maxaffected): `maxAffected`
- [x] [`stripNulls`](https://supabase.com/docs/reference/javascript/using-modifiers-stripnulls): `stripNulls`
- [x] [`retry`](https://supabase.com/docs/reference/javascript/using-modifiers-retry): `retry`
- [x] [`setHeader`](https://supabase.com/docs/reference/javascript/using-modifiers-setheader): `setHeader`

`returns` and `overrideTypes` set TypeScript types, and `throwOnError` makes errors throw: here, rows decode with `FromJSON`, and errors are always values.

</details>

<details>
<summary><b>Realtime</b> &nbsp;<code>supabase.channel</code> &nbsp;13 of 13</summary>

- [x] [`channel`](https://supabase.com/docs/reference/javascript/channel): `channelSub` (a `Sub`), with `ChannelOptions` for broadcast, presence and private channels
- [x] [`on`](https://supabase.com/docs/reference/javascript/on): the listeners `OnPostgresChanges`, `OnBroadcast`, `OnPresenceSync`, `OnPresenceJoin`, `OnPresenceLeave`, `OnSystem`
- [x] [`subscribe`](https://supabase.com/docs/reference/javascript/subscribe): `channelSub`, which reports the `ChannelStatus`
- [x] [`send`](https://supabase.com/docs/reference/javascript/send): `sendBroadcast`
- [x] [`track`](https://supabase.com/docs/reference/javascript/track): `track`
- [x] [`untrack`](https://supabase.com/docs/reference/javascript/untrack): `untrack`
- [x] [`unsubscribe`](https://supabase.com/docs/reference/javascript/unsubscribe): when the `Sub` stops
- [x] [`removeChannel`](https://supabase.com/docs/reference/javascript/removechannel): when the `Sub` stops
- [x] [`httpSend`](https://supabase.com/docs/reference/javascript/httpsend): `httpSend`, to a channel or with none
- [x] [`presenceState`](https://supabase.com/docs/reference/javascript/presencestate): `presenceState`
- [x] [`getChannels`](https://supabase.com/docs/reference/javascript/getchannels): `getChannels` (the topics)
- [x] [`removeAllChannels`](https://supabase.com/docs/reference/javascript/removeallchannels): `removeAllChannels`
- [x] [`setAuth`](https://supabase.com/docs/reference/javascript/setauth): `setAuth`

The socket's own methods (`connect`, `disconnect`, heartbeats and the like) are left to supabase-js.

</details>

<details>
<summary><b>Storage</b> &nbsp;<code>supabase.storage</code> &nbsp;20 of 21</summary>

**Buckets**

- [x] [`listBuckets`](https://supabase.com/docs/reference/javascript/file-buckets-listbuckets): `listBuckets`
- [x] [`getBucket`](https://supabase.com/docs/reference/javascript/file-buckets-getbucket): `getBucket`
- [x] [`createBucket`](https://supabase.com/docs/reference/javascript/file-buckets-createbucket): `createBucket`
- [x] [`updateBucket`](https://supabase.com/docs/reference/javascript/file-buckets-updatebucket): `updateBucket`
- [x] [`deleteBucket`](https://supabase.com/docs/reference/javascript/file-buckets-deletebucket): `deleteBucket`
- [ ] [`getBucketLifecycle`](https://supabase.com/docs/reference/javascript/file-buckets-getbucketlifecycle)

**Files**

- [x] [`upload`](https://supabase.com/docs/reference/javascript/file-buckets-upload): `uploadFile`
- [x] [`update`](https://supabase.com/docs/reference/javascript/file-buckets-update): `replaceFile`
- [x] [`move`](https://supabase.com/docs/reference/javascript/file-buckets-move): `moveFile`
- [x] [`copy`](https://supabase.com/docs/reference/javascript/file-buckets-copy): `copyFile`
- [x] [`download`](https://supabase.com/docs/reference/javascript/file-buckets-download): `downloadFile`
- [x] [`remove`](https://supabase.com/docs/reference/javascript/file-buckets-remove): `deleteFiles`
- [x] [`list`](https://supabase.com/docs/reference/javascript/file-buckets-list): `listAllFiles`
- [x] [`createSignedUrl`](https://supabase.com/docs/reference/javascript/file-buckets-createsignedurl): `createSignedUrl`
- [x] [`createSignedUrls`](https://supabase.com/docs/reference/javascript/file-buckets-createsignedurls): `createSignedUrls`
- [x] [`createSignedUploadUrl`](https://supabase.com/docs/reference/javascript/file-buckets-createsigneduploadurl): `createSignedUploadUrl`
- [x] [`uploadToSignedUrl`](https://supabase.com/docs/reference/javascript/file-buckets-uploadtosignedurl): `uploadToSignedUrl`
- [x] [`getPublicUrl`](https://supabase.com/docs/reference/javascript/file-buckets-getpublicurl): `getPublicUrl`
- [x] [`exists`](https://supabase.com/docs/reference/javascript/file-buckets-exists): `fileExists`
- [x] [`info`](https://supabase.com/docs/reference/javascript/file-buckets-info): `fileInfo`
- [x] [`listV2`](https://supabase.com/docs/reference/javascript/file-buckets-listv2): `listFilesV2`

`getBucketLifecycle` waits for the Supabase CLI's local stack, where the tests run: it has bucket lifecycles off.

Left out on purpose, as each needs the secret key, which a page must never have: emptying a bucket (`emptyBucket`, since Storage made it need the secret key in August 2026: `deleteFiles` of the bucket's files does it with a user's key), changing a bucket's lifecycle (`updateBucketLifecycle`, `deleteBucketLifecycle`), the CDN's cache (`purgeCache`, `purgeBucketCache`), analytics buckets (`supabase.storage.analytics`) and vector buckets (`supabase.storage.vectors`).

</details>

<details>
<summary><b>Edge Functions</b> &nbsp;<code>supabase.functions</code> &nbsp;2 of 2</summary>

- [x] [`invoke`](https://supabase.com/docs/reference/javascript/functions-invoke): `invoke`, `invokeWith`
- [x] [`setAuth`](https://supabase.com/docs/reference/javascript/functions-setauth): `setAuth`, of an invoke's options

</details>

## License

[BSD-3-Clause](LICENSE)
