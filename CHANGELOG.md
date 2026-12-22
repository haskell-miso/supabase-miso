# Revision history for supabase-miso

## Unreleased

* With GHC's WebAssembly backend, which has no `js-sources`, the library
  evaluates its glue (`js/supabase-miso.js`) itself the first time it is
  called, as miso does its own JavaScript: the page need not load it (a
  page that does still works).
* CI runs the integration tests on the tests app built with GHC's
  WebAssembly backend too (`tests/ghc/build.sh`), not only with MicroHs:
  126 of 126 pass on both.
* The example app: a late change of a todo (Realtime's news of an update,
  which can come after the next update's answer) no longer undoes a later
  one.  Its todos have a `version`, one more at each update (a trigger, in
  `tests/supabase/migrations`), and it keeps only a later version.

## 0.3.0.0 -- 2026-12-21

### Upgrading from 0.2.0.0

* `emptyBucket` is gone: Supabase Storage has needed the secret key to
  empty a bucket since August 2026 (supabase/storage#1334), and a page must
  never have it.  `deleteFiles` of the bucket's files (`listAllFiles`)
  empties it with a user's key, as the bucket's policies allow.
* `AuthChangeEvent` has `MfaChallengeVerified`: a `case` of its
  constructors needs one more.

The rest of supabase-js 2.120.1 that a page may call: 138 of the 139
methods, each function with a test against a local Supabase.

* `Supabase.Miso.Auth`: ID tokens (`signInWithIdToken`,
  `linkIdentityWithIdToken`), SSO (`signInWithSSO`), Web3 wallets
  (`signInWithWeb3`, Solana or Ethereum), passkeys (`signInWithPasskey`,
  `registerPasskey`, and `passkeyList`, `passkeyUpdate`, `passkeyDelete`
  and the `passkeyStart`/`passkeyVerify` steps), MFA (`mfaEnroll`,
  `mfaChallenge`, `mfaVerify`, `mfaChallengeAndVerify`, `mfaUnenroll`,
  `mfaGetAuthenticatorAssuranceLevel`, `mfaListFactors`), the OAuth
  server's consent (`oauthGetAuthorizationDetails`,
  `oauthApproveAuthorization`, `oauthDenyAuthorization`, `oauthListGrants`,
  `oauthRevokeGrant`), sessions (`getClaims`, `refreshSession`,
  `setSession`, `exchangeCodeForSession`, `initialize`, `startAutoRefresh`,
  `stopAutoRefresh`, `dispose`), identities (`getUserIdentities`,
  `linkIdentity`, `unlinkIdentity`), and `reauthenticate`.
  `AuthChangeEvent` has `MfaChallengeVerified`.
* `Supabase.Miso.Database`: `schema` and `getOpenApiSpec`; the filters
  `likeAllOf`, `likeAnyOf`, `ilikeAllOf`, `ilikeAnyOf`, `isDistinct`,
  `regexMatch`, `regexIMatch`, `rangeGt`, `rangeGte`, `rangeLt`, `rangeLte`
  and `rangeAdjacent`; the modifiers `orderWith` (where the nulls go, or a
  referenced table), `limitIn`, `rangeIn`, `csv`, `geojson`, `explain`,
  `rollback`, `maxAffected`, `stripNulls`, `retry`, `setHeader` and
  `abortSignal` (with `timeoutSignal`, or an `AbortController`).
* `Supabase.Miso.Realtime`: `httpSend` (to a channel a `channelSub` has, or
  with none), `presenceState`, `getChannels` (the topics),
  `removeAllChannels` and `setAuth`.
* `Supabase.Miso.Storage`: `fileExists` (a missing file is `False`),
  `fileInfo` and `listFilesV2`.
* `Supabase.Miso.Edge`: `setAuth`, of an invoke's options (supabase-js
  makes a new functions client each time it is asked for one).
* Left out on purpose, as `supabase.auth.admin` is, since each needs the
  secret key: emptying a bucket (above), changing a bucket's lifecycle
  (`updateBucketLifecycle`, `deleteBucketLifecycle`), analytics and vector
  buckets, and purging the CDN's cache.  `getBucketLifecycle` waits for
  the Supabase CLI's local stack, which has bucket lifecycles off.
* The supabase.com links of the API docs are the reference's current ones
  (two were 404s).
* The tests call every exported function.  Their local Supabase has a
  passkey relying party (Chrome's virtual authenticator makes the
  passkeys), TOTP MFA, Solana sign-ins, the OAuth server, and an OpenID
  Connect issuer for ID tokens (`tests/supabase/functions/oidc`); the
  client uses the PKCE flow, so an email's link brings back a code.

## 0.2.0.0 -- 2026-12-20

### Upgrading from 0.1.0.0

Every error callback gets a `SupabaseError` (its message is `errMessage`),
and the database calls are a query, built as supabase-js chains it
(`import qualified Supabase.Miso.Database as DB`, and `&` from `Data.Function`):

| 0.1.0.0 | 0.2.0.0 |
|---------|---------|
| `(MisoString -> action)`, the error callback | `(SupabaseError -> action)` |
| `select "todos" "*" opts ok err` | `DB.runQuery (DB.from "todos" & DB.selectWith opts "*") ok err` |
| `selectWithFilters "todos" "*" [eq "done" False] opts ok err` | `DB.runQuery (DB.from "todos" & DB.selectWith opts "*" & DB.eq "done" False) ok err` |
| `insert "todos" row opts ok err` | `DB.runQuery_ (DB.from "todos" & DB.insertWith opts row) done err`, or `& DB.select "*" & DB.single` and `DB.runQuery` for the row |
| `upsert "todos" row opts ok err` | `DB.runQuery_ (DB.from "todos" & DB.upsertWith opts row) done err` |
| `updateTable "todos" values [eq "id" 1] opts ok err` | `DB.runQuery_ (DB.from "todos" & DB.updateWith opts values & DB.eq "id" 1) done err` |
| `deleteFrom "todos" [eq "id" 1] opts ok err` | `DB.runQuery_ (DB.from "todos" & DB.deleteWith opts & DB.eq "id" 1) done err` |
| `Filter`, `FilterOperator`, a list of filters | `DB.eq`, `DB.neq`, ... (`Query -> Query`), joined with `&` |
| `signUpEmail`, `signUpPhone`, `signInWithPassword` answer an `AuthResponse` | they answer `AuthData` (`adUser`, `adSession`) |
| `signOut opts (\_ -> done) err`, `resetPasswordForEmail email opts (\_ -> done) err` | `signOut opts done err`, `resetPasswordForEmail email opts done err` |
| Storage's `column`, `order`, `limit`, `offset`, `search`, `sortBy` | `sortColumn`, `sortOrder`, `listLimit`, `listOffset`, `listSearch`, `listSortBy` |
| `runSupabase`, `runSupabaseFrom`, `runSupabaseQuery`, `runSupabaseSelect`, `runSupabaseUpdate`, `runSupabaseDelete`, and the callbacks (`successCallback`, ...) | `callSupabase`, `callSupabase_` or `callSupabaseWith`, of `Step`s (a method the library does not have yet) |

The page makes the supabase-js client before the app starts (see the
README): `supabase-miso` reads `globalThis.supabase`.

Realtime and Edge Functions (#18):

* `Supabase.Miso.Realtime`: `channelSub`, a channel as a `Sub`, with
  listeners of Postgres changes (`Change`, its rows as `Value`s),
  broadcasts, presence (sync, join, leave) and system messages; it reports
  its `ChannelStatus`, and removes the channel when it stops, with no more
  reports from its listeners (the glue stops calling them, also when the
  leave fails and realtime-js keeps the channel).  One `channelSub` for a name: a second one
  reports an error (supabase-js would give it the first one's channel),
  and one of a name that a stopping `channelSub` has waits for its channel
  to go (a component that remounts).  A listener or subscription that
  fails removes the channel, and frees the callbacks.
  `sendBroadcast`, `track` and `untrack` send on a subscribed channel (the
  glue's `supabaseMiso.channel`, which reports a status other than `ok` as
  an error).
* `Supabase.Miso.Edge`: `invoke` and `invokeWith`.  The body is sent as
  JSON (supabase-js would send a string as text).  An error answer of a
  function has its status, and its body in `errDetails`.
* `Core.callGlue` calls a function of the glue.
* The tests cover them: changes of the todos table (in the
  `supabase_realtime` publication), broadcast and presence, and an Edge
  Function (`tests/supabase/functions/hello`).

Auth (#18):

* `authStateSub`, the auth state as a `Sub` (`createSub`): the event and
  the session at every change, from `InitialSession` on; the listener goes
  when the component unmounts (it is added at once, with no await, so a
  component that unmounts as it mounts leaves none).  `onAuthStateChange`
  is the same as an effect.
* Magic links and one-time passwords: `signInWithOtp` (an email or a
  phone) and `verifyOtp` (an email's or an SMS's code, or a link's token
  hash); `resend`.
* `signInWithOAuth` (it answers the provider's URL),
  `signInAnonymously`, and `signInWithPhonePassword`.
* `getSession`, `getUser` and `updateUser`.
* `User` has `userIsAnonymous`; `AuthData`, `User`, `Session`, `Identity`,
  `IdentityData` and `AppMetadata` derive `Eq`, so a model can hold them.
* The example app is a todo list with these sign-ins (password, magic link,
  GitHub, anonymous), on the tests' local Supabase.
* The tests cover them: the magic link from Mailpit (which `run.mjs`
  serves to the page), phone sign-ins with a test number, anonymous users.

The query builder (#18):

* Breaking: `Supabase.Miso.Database` builds a query as supabase-js chains
  it: `from` or `rpc`, then `select`, `insert`, `update`, `upsert` or
  `delete`, then filters and modifiers, joined with `&`; `runQuery`,
  `runQuery_`, `runQueryCount` and `runCount` run it.  It replaces
  `select`, `selectWithFilters`, `insert`, `upsert`, `updateTable`,
  `deleteFrom`, `Filter` and `FilterOperator`.
* The rows come decoded (`FromJSON`), and writes answer the rows they wrote
  when a `select` follows (`.insert(row).select().single()`).
* Modifiers: `order`, `limit`, `range`, `single` and `maybeSingle`.
* Filters: `eq`, `neq`, `gt`, `gte`, `lt`, `lte`, `like`, `ilike`, `is`,
  `in_`, `notIn`, `contains`, `containedBy`, `overlaps`, `textSearch`,
  `match`, `not_`, `or_` and `filter_`.
* `rpc` and `rpcWith` call a Postgres function.
* Counts: the options' `Count` was sent, but its answer was dropped;
  `runQueryCount` answers it with the rows, and `runCount` alone.
* Breaking: `Supabase.Miso.Storage`'s `column`, `order`, `limit`, `offset`,
  `search` and `sortBy` are `sortColumn`, `sortOrder`, `listLimit`,
  `listOffset`, `listSearch` and `listSortBy`, so as not to clash with the
  query builder (or `Miso`'s `offset`).

Errors, and how calls are made (#18):

* Breaking: every error callback gets a `SupabaseError` (`Supabase.Miso.Core`)
  instead of a message: `errMessage`, and the `errCode`, `errStatus`,
  `errDetails` and `errHint` supabase-js gives (`invalid_credentials`,
  `23505`, ...).
* Breaking: a call is a list of `Step`s from the client, which the glue runs
  (`supabaseMiso.run`) and `runSteps` awaits (`Miso.DSL.await`): no callbacks
  are made for it, so none are left to free.  `callSupabase`,
  `callSupabase_` and `callSupabaseWith` make an effect of one; a method the
  library does not have yet can be called with them.  `runSupabase`,
  `runSupabaseFrom`, `runSupabaseQuery`, `runSupabaseSelect`,
  `runSupabaseUpdate`, `runSupabaseDelete`, `emptyArgs`, `successCallback`,
  `successCallbackFile`, `errorCallback`, `authStateChangeCallback` and
  `subscriptionCallback` are gone.
* Breaking: `signUpEmail`, `signUpPhone` and `signInWithPassword` answer
  `AuthData` (`AuthResponse`, whose `arError` was always `Nothing`, is
  gone); `signOut` and `resetPasswordForEmail` take an action, not a
  function of the (null) data.
* `onAuthStateChange` reports a session it cannot decode as an error (it
  called back with `Nothing`, as when signed out), and its subscription's
  `subUnsubscribe` frees the listener.
* The glue says so when `globalThis.supabase` is not a client.
* No orphan `ToJSON` / `FromJSON UTCTime` instances; `SupabaseResult`, which
  was not used, is gone.
* The README makes the client in the page (`index.html`), with supabase-js
  2.120.1 and a publishable key, before the app starts: `scripts` loads a
  module after the app has started.  The example app does the same.
* Integration tests (`tests/`): a miso app that runs the library against a
  local Supabase, in a headless Chrome (`tests/run.mjs`), and a CI job.

Fixes:

* Every call reports back: the success callback gets the data also when it
  is null (insert or upsert without `.select()`, update, delete, signOut),
  and the error callback gets the error's message, also when the request
  fails (a rejected promise) or the call throws, and when the glue is not
  loaded (a JS exception would stop the MicroHs runtime, so the glue
  answers its errors, and is not called when it is missing).  A network
  error has no code, hint or status (it had "", "" and 0).
* A `Subscription`'s `subUnsubscribe` stops it once: again does nothing
  (it freed the listener again).
* `onAuthStateChange` and `getPublicUrl` no longer throw (their results are
  not promises).  The auth listener gets the event and the session, and the
  subscription's `unsubscribe` works.
* Options left as `Nothing` are left out, not sent as null: `upsert` sent
  `on_conflict=null`, and `defaultToNull` changed.
* Signing up or in decodes what supabase-js answers, `{ user, session }`
  (`AuthResponse` expected `{ data, error }`, so it never decoded).
  `adSession` is a `Maybe Session` (no session until the email is
  confirmed), optional user fields may be missing, and timestamps are ISO
  8601 (`2026-10-13T12:00:00.123456Z`).  `identityLastSignInAt` is a
  `Maybe UTCTime`.
* `ToJSON Identity` wrote its `id` as `identity_id`.
* Exported `signUpPhone`, `Session`, `IdentityData`, `Email`, `Phone` and
  `Password`.
* `js/supabase-miso.js` is a `js-sources` of the library, not only of the
  example app.

## 0.1.0.0 -- YYYY-mm-dd

* First version. Released on an unsuspecting world.
