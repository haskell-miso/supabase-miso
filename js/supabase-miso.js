// The glue between supabase-miso and supabase-js: the client is
// globalThis.supabase, made with supabase.createClient(url, key) before the
// app starts.
//
// A call is a chain of steps from the client: a step is [name], a property
// (auth, storage, functions), or [name, args], a method call.  So
// supabase.storage.from('avatars').upload(path, file) is
//   [['storage'], ['from', ['avatars']], ['upload', [path, file]]]
//
// supabaseMiso.run(steps) answers a promise that does not reject (and
// supabaseMiso.runNow(steps), for an answer that is not a promise, answers
// at once):
//   { ok: true, data, count }  the answer's data (null when it has none), and
//                              its count (null unless the query asked for one)
//   { ok: false, error }       { message, code, status, details, hint }, the
//                              fields the error has
// for an answer { data, error } (or a promise of one), a rejected promise (a
// network error), or a step that throws.  An answer that is not a promise
// (getPublicUrl, onAuthStateChange) is read the same way.  The Haskell side
// awaits it (Miso.DSL.await).
(function () {
  function client() {
    const c = globalThis["supabase"];
    if (!c || typeof c.from !== "function")
      throw new Error(
        "globalThis.supabase is not a Supabase client: create it with " +
          "supabase.createClient(url, key) before the app starts"
      );
    return c;
  }

  // AuthError has code and status, PostgrestError code, details and hint
  // (the HTTP status is the answer's), StorageApiError status and statusCode,
  // FunctionsHttpError the Response as its context.
  function toError(e, answer) {
    const error = {
      message: e && typeof e.message === "string" ? e.message : String(e),
    };
    if (e && typeof e === "object") {
      // (a network error has an empty code and hint, and status 0: none)
      if (e.code !== undefined && e.code !== null && e.code !== "") error.code = String(e.code);
      else if (typeof e.statusCode === "string" && e.statusCode) error.code = e.statusCode;
      if (typeof e.status === "number" && e.status > 0) error.status = e.status;
      else if (e.context && typeof e.context.status === "number" && e.context.status > 0)
        error.status = e.context.status;
      else if (answer && typeof answer.status === "number" && answer.status > 0)
        error.status = answer.status;
      if (typeof e.details === "string" && e.details) error.details = e.details;
      if (typeof e.hint === "string" && e.hint) error.hint = e.hint;
    }
    return error;
  }

  function settle(run) {
    let result;
    try {
      result = run();
    } catch (e) {
      return Promise.resolve({ ok: false, error: toError(e) });
    }
    return Promise.resolve(result).then(read, (e) => ({ ok: false, error: toError(e) }));
  }

  // settle, for an answer that is not a promise (onAuthStateChange): at once
  function settleNow(run) {
    try {
      return read(run());
    } catch (e) {
      return { ok: false, error: toError(e) };
    }
  }

  function read(answer) {
    return answer && answer.error
      ? { ok: false, error: toError(answer.error, answer) }
      : {
          ok: true,
          data: answer && answer.data !== undefined ? answer.data : null,
          count: answer && typeof answer.count === "number" ? answer.count : null,
        };
  }

  function walk(steps) {
    let o = client();
    for (const [name, args] of steps) o = args === undefined ? o[name] : o[name](...args);
    return o;
  }

  globalThis["supabaseMiso"] = {
    run: (steps) => settle(() => walk(steps)),
    runNow: (steps) => settleNow(() => walk(steps)),
  };
})();
