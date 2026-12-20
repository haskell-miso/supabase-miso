# Revision history for supabase-miso

## Unreleased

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

Fixes, checked against supabase-js 2.117.3:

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
* `updateTable` passes its values, filters and options as the glue reads
  them (they did not match).
* `selectWithFilters` and `deleteFrom` pass `count` and `head` as options of
  `select` and `delete` (there is no `query.count()` or `query.head()`).
* Options left as `Nothing` are left out, not sent as null: `upsert` sent
  `on_conflict=null`, and `defaultToNull` changed.
* `AuthResponse` reads what the success callback gets, `{ user, session }`
  (it expected `{ data, error }`, so signing up or in never decoded).
  `adSession` is a `Maybe Session` (no session until the email is
  confirmed), optional user fields may be missing, and timestamps are ISO
  8601 (`2026-10-13T12:00:00.123456Z`).  `identityLastSignInAt` is a
  `Maybe UTCTime`.
* `ToJSON Identity` wrote its `id` as `identity_id`.
* Exported `signUpPhone`, `Session`, `IdentityData`, `Email`, `Phone` and
  `Password`.
* `js/supabase-miso.js` is a `js-sources` of the library, not only of the
  example app.
* `Supabase.Miso.Core.runSupabaseUpdate` takes the table and
  `[values, filters, options]`.
* The README and example import supabase-js 2.117.3, not the latest.

## 0.1.0.0 -- YYYY-mm-dd

* First version. Released on an unsuspecting world.
