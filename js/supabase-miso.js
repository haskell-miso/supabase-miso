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
//
// supabaseMiso.channel(topic, name, args) calls a method of a realtime
// channel a channelSub subscribed to (send, track, untrack), and answers as
// run does: 'ok' is { ok: true }, another status ('timed out', 'error') an
// error.  supabaseMiso.presenceState(topic) is such a channel's presence
// state, at once (as runNow).  supabaseMiso.httpSend(topic, private, event,
// payload, options) broadcasts over REST, with the channel a channelSub
// subscribed to, or one made for it and removed after (no one else's: a
// channelSub of the topic waits for its removal).
// supabaseMiso.channels() is the names of the client's channels (not those
// of sends).
// supabaseMiso.client() is the client, or throws.
//
// A channelSub's channel: supabaseMiso.closed(topic) answers once no
// channel of the name is left from a channelSub that stopped (a component
// that remounts), supabaseMiso.open(topic, params, listeners, status) makes
// the channel, adds the listeners ([type, filter, callback]) and subscribes,
// at once (as runNow; the channel, or an error, when one of the name is
// open: supabase-js would give that one), and supabaseMiso.remove(channel)
// removes it.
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

  // The body of an Edge Function's error answer (its Response, the error's
  // context), for the details: what the function said went wrong.
  async function responseBody(e) {
    try {
      if (e && e.context && typeof e.context.clone === "function")
        return await e.context.clone().text();
    } catch (_) {}
    return undefined;
  }

  function settle(run) {
    let result;
    try {
      result = run();
    } catch (e) {
      return Promise.resolve({ ok: false, error: toError(e) });
    }
    return Promise.resolve(result).then(
      async (answer) => {
        if (answer && answer.error) {
          const error = toError(answer.error, answer);
          if (error.details === undefined) {
            const body = await responseBody(answer.error);
            if (body) error.details = body;
          }
          return { ok: false, error };
        }
        return answered(answer);
      },
      (e) => ({ ok: false, error: toError(e) })
    );
  }

  // settle, for an answer that is not a promise (onAuthStateChange): at once
  function settleNow(run) {
    try {
      const answer = run();
      if (answer && answer.error) return { ok: false, error: toError(answer.error, answer) };
      return answered(answer);
    } catch (e) {
      return { ok: false, error: toError(e) };
    }
  }

  function answered(answer) {
    return {
      ok: true,
      data: answer && answer.data !== undefined ? answer.data : null,
      count: answer && typeof answer.count === "number" ? answer.count : null,
    };
  }

  // the channels httpSend makes for a send with no channelSub's: no one
  // else's (a channelSub of the topic waits for their removal, in closed)
  const sending = new WeakSet();

  function channels() {
    return client()
      .getChannels()
      .filter((c) => !sending.has(c));
  }

  function openChannel(topic) {
    return channels().find((c) => c.topic === "realtime:" + topic);
  }

  function subscribed(topic) {
    const channel = openChannel(topic);
    if (!channel)
      throw new Error(`no channel ${topic}: subscribe to it with channelSub first`);
    return channel;
  }

  async function onChannel(topic, name, args) {
    const channel = subscribed(topic);
    const status = await channel[name](...args);
    if (status !== "ok") throw new Error(`${name} on the channel ${topic}: ${status}`);
    return { data: null };
  }

  // (realtime-js answers { success: true }, or rejects with the server's
  // message)
  async function httpSend(topic, isPrivate, event, payload, options) {
    const open = openChannel(topic);
    if (open) {
      await open.httpSend(event, payload, options);
      return { data: null };
    }
    // (realtime-js gives the channel of the topic another send made, which
    // the first send to finish removes: the REST call does not need it)
    const channel = client().channel(topic, { config: { private: isPrivate } });
    sending.add(channel);
    const sent = channel.httpSend(event, payload, options);
    const removal = sent
      .catch(() => {})
      .then(() => remove(channel))
      .finally(() => {
        if (removing.get(channel.topic) === removal) removing.delete(channel.topic);
      });
    removing.set(channel.topic, removal);
    await sent;
    return { data: null };
  }

  // the removals of channels (promises), by topic
  const removing = new Map();
  // a channel's callbacks (Haskell's) are called until it is removed, then
  // never: realtime-js keeps a channel whose leave failed, with them, and
  // supabase-miso frees them.  The channel's function stops them.
  const stops = new WeakMap();

  function isOpen(name) {
    return client()
      .getChannels()
      .some((c) => c.topic === name);
  }

  // A channel of the name: the removal of one, or one that a stopping
  // channelSub is about to remove (a little while)
  async function closed(topic) {
    const name = "realtime:" + topic;
    for (let waited = 0; isOpen(name) && waited < 1000; ) {
      const removal = removing.get(name);
      if (removal) await removal;
      else {
        await new Promise((resolve) => setTimeout(resolve, 25));
        waited += 25;
      }
    }
    return { data: null };
  }

  function open(topic, params, listeners, status) {
    if (isOpen("realtime:" + topic))
      throw new Error(`a channel named ${topic} is open already: one channelSub for a name`);
    const channel = client().channel(topic, params);
    let live = true;
    const gate = (callback) => (...args) => {
      if (live) callback(...args);
    };
    stops.set(channel, () => (live = false));
    try {
      for (const [type, filter, callback] of listeners) channel.on(type, filter, gate(callback));
      channel.subscribe(gate(status));
    } catch (e) {
      remove(channel);
      throw e;
    }
    return { data: channel };
  }

  function remove(channel) {
    stops.get(channel)?.();
    stops.delete(channel);
    // gone already (the server closed it): removing it would remove a newer
    // channel of its name too, as realtime-js removes by name
    if (!client().getChannels().includes(channel)) return Promise.resolve({ data: null });
    const topic = channel.topic;
    const removal = client()
      .removeChannel(channel)
      .catch(() => "error")
      .finally(() => {
        if (removing.get(topic) === removal) removing.delete(topic);
      });
    removing.set(topic, removal);
    return removal.then(() => ({ data: null }));
  }

  function walk(steps) {
    let o = client();
    for (const [name, args] of steps) o = args === undefined ? o[name] : o[name](...args);
    return o;
  }

  globalThis["supabaseMiso"] = {
    run: (steps) => settle(() => walk(steps)),
    runNow: (steps) => settleNow(() => walk(steps)),
    channel: (topic, name, args) => settle(() => onChannel(topic, name, args)),
    presenceState: (topic) => settleNow(() => ({ data: subscribed(topic).presenceState() })),
    httpSend: (topic, isPrivate, event, payload, options) =>
      settle(() => httpSend(topic, isPrivate, event, payload, options)),
    channels: () =>
      settleNow(() => ({
        data: channels().map((c) => c.topic.replace(/^realtime:/, "")),
      })),
    closed: (topic) => settle(() => closed(topic)),
    open: (topic, params, listeners, status) => settleNow(() => open(topic, params, listeners, status)),
    remove: (channel) => settle(() => remove(channel)),
    client,
  };
})();
