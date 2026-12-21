// Runs the integration tests: serves public/ (what miso build made), opens it
// in a headless Chrome with the local Supabase's URL and key, and prints the
// results the tests app shows.  Exits with 1 when a test fails, or when the
// tests do not finish in time.
//
//   supabase start      # in tests/
//   miso build          # in tests/
//   node run.mjs        # or: bun run.mjs
//
// PUBLIC_DIR serves another build of the tests app: public-ghc, GHC's
// WebAssembly backend's (ghc/build.sh).
//
// CHROME is the browser (google-chrome-stable, google-chrome or chromium,
// the first that runs), SUPABASE the supabase CLI; SUPABASE_URL,
// SUPABASE_KEY and MAILPIT_URL default to the ones `supabase status` shows
// (the publishable key, or the anon key of an older CLI).  TEST_TIMEOUT is
// in seconds.
//
// The page reads the emails Supabase sent (a magic link) from Mailpit,
// which this server serves at /mailpit/: Mailpit's API allows no other
// origin.  /redirect-of?url= answers where a link (an email's, to the
// project) redirects: { status, location }, which a page's fetch cannot
// read.
// /oauth-test/authorization registers an OAuth client with the
// project (its OAuth 2.1 server), and starts an authorization of it, for the
// page to approve or deny: { client_id, authorization_id }.
//
// The page is at localhost (a passkey's relying party is a domain, not an
// address), and Chrome has a virtual authenticator, which makes and uses
// passkeys with no one to touch it.
import { execFileSync, spawn } from "node:child_process";
import { createHash, randomBytes } from "node:crypto";
import { mkdtempSync, rmSync } from "node:fs";
import { readFile } from "node:fs/promises";
import { createServer } from "node:http";
import { tmpdir } from "node:os";
import { dirname, extname, join, normalize, sep } from "node:path";
import { fileURLToPath } from "node:url";

const here = dirname(fileURLToPath(import.meta.url));
const publicDir = join(here, process.env.PUBLIC_DIR || "public");
const port = 55380; // the site_url of supabase/config.toml
const timeout = Number(process.env.TEST_TIMEOUT || 180) * 1000;

function supabaseStatus() {
  const out = execFileSync(process.env.SUPABASE || "supabase", ["status", "-o", "env"], {
    cwd: here,
    encoding: "utf8",
    stdio: ["ignore", "pipe", "ignore"],
  });
  const env = {};
  for (const line of out.split("\n")) {
    const m = line.match(/^([A-Z_]+)="?(.*?)"?$/);
    if (m) env[m[1]] = m[2];
  }
  return env;
}

let url = process.env.SUPABASE_URL;
let key = process.env.SUPABASE_KEY;
let mailpit = process.env.MAILPIT_URL;
if (!url || !key || !mailpit) {
  const status = supabaseStatus();
  url ||= status.API_URL;
  key ||= status.PUBLISHABLE_KEY || status.ANON_KEY;
  mailpit ||= status.MAILPIT_URL || status.INBUCKET_URL;
}
if (!url || !key || !mailpit) {
  console.error(
    "no Supabase URL, key or Mailpit URL: run supabase start in tests/, " +
      "or set SUPABASE_URL, SUPABASE_KEY and MAILPIT_URL"
  );
  process.exit(1);
}

const types = {
  ".html": "text/html",
  ".js": "text/javascript",
  ".mjs": "text/javascript",
  ".wasm": "application/wasm",
  ".json": "application/json",
};
// The redirect of /oauth/authorize is where the consent page would be,
// with the authorization's id
async function oauthAuthorization() {
  const redirectUri = `http://localhost:${port}/oauth/callback`;
  const registered = await fetch(`${url}/auth/v1/oauth/clients/register`, {
    method: "POST",
    headers: { "content-type": "application/json", apikey: key },
    body: JSON.stringify({ client_name: "supabase-miso tests", redirect_uris: [redirectUri] }),
  });
  const client = await registered.json();
  if (!registered.ok) throw new Error(`register: ${registered.status} ${JSON.stringify(client)}`);
  const verifier = randomBytes(32).toString("base64url");
  const authorize = new URL(`${url}/auth/v1/oauth/authorize`);
  authorize.search = new URLSearchParams({
    response_type: "code",
    client_id: client.client_id,
    redirect_uri: redirectUri,
    code_challenge: createHash("sha256").update(verifier).digest("base64url"),
    code_challenge_method: "S256",
    state: "tests",
  }).toString();
  const answer = await fetch(authorize, { redirect: "manual", headers: { apikey: key } });
  const location = answer.headers.get("location");
  const id = location && new URL(location, url).searchParams.get("authorization_id");
  if (!id) throw new Error(`authorize: ${answer.status} ${location} ${await answer.text()}`);
  return { client_id: client.client_id, authorization_id: id };
}

const server = createServer(async (req, res) => {
  if (req.url.startsWith("/redirect-of?")) {
    try {
      const link = new URL(new URL(req.url, "http://localhost").searchParams.get("url"));
      if (link.origin !== new URL(url).origin) {
        res.writeHead(403, { "content-type": "application/json" }).end(JSON.stringify({ error: "not the project's" }));
        return;
      }
      const answer = await fetch(link, { redirect: "manual" });
      const body = JSON.stringify({ status: answer.status, location: answer.headers.get("location") });
      res.writeHead(200, { "content-type": "application/json" }).end(body);
    } catch (e) {
      res.writeHead(502, { "content-type": "application/json" }).end(JSON.stringify({ error: String(e) }));
    }
    return;
  }
  if (req.url === "/oauth-test/authorization") {
    try {
      const body = JSON.stringify(await oauthAuthorization());
      res.writeHead(200, { "content-type": "application/json" }).end(body);
    } catch (e) {
      res.writeHead(502, { "content-type": "application/json" }).end(JSON.stringify({ error: String(e) }));
    }
    return;
  }
  if (req.url.startsWith("/mailpit/")) {
    try {
      const upstream = await fetch(mailpit + req.url.slice("/mailpit".length));
      res.writeHead(upstream.status, {
        "content-type": upstream.headers.get("content-type") || "application/json",
      });
      res.end(Buffer.from(await upstream.arrayBuffer()));
    } catch (e) {
      res.writeHead(502).end(String(e));
    }
    return;
  }
  let path = decodeURIComponent(new URL(req.url, "http://localhost").pathname);
  if (path.endsWith("/")) path += "index.html";
  const file = normalize(join(publicDir, path));
  if (!file.startsWith(publicDir + sep)) {
    res.writeHead(403).end();
    return;
  }
  try {
    const body = await readFile(file);
    res.writeHead(200, {
      "content-type": types[extname(file)] || "application/octet-stream",
      "cache-control": "no-store",
    });
    res.end(body);
  } catch {
    res.writeHead(404).end();
  }
});
await new Promise((resolve) => server.listen(port, "127.0.0.1", resolve));

function findChrome() {
  const candidates = process.env.CHROME
    ? [process.env.CHROME]
    : ["google-chrome-stable", "google-chrome", "chromium", "chromium-browser"];
  for (const c of candidates) {
    try {
      execFileSync(c, ["--version"], { stdio: "ignore" });
      return c;
    } catch {}
  }
  throw new Error("no Chrome found: set CHROME");
}

const profile = mkdtempSync(join(tmpdir(), "supabase-miso-tests-"));
const chrome = spawn(
  findChrome(),
  [
    "--headless=new",
    "--no-first-run",
    "--no-default-browser-check",
    `--user-data-dir=${profile}`,
    "--remote-debugging-port=0",
    ...(process.env.CI ? ["--no-sandbox"] : []),
    "about:blank",
  ],
  { stdio: ["ignore", "ignore", "pipe"] }
);

function cleanUp() {
  chrome.kill();
  server.close();
  try {
    rmSync(profile, { recursive: true, force: true });
  } catch {}
}

const browserWs = await new Promise((resolve, reject) => {
  let err = "";
  chrome.stderr.on("data", (chunk) => {
    err += chunk;
    const m = err.match(/DevTools listening on (ws:\/\/\S+)/);
    if (m) resolve(m[1]);
  });
  chrome.on("exit", (code) => reject(new Error(`Chrome exited (${code}): ${err}`)));
});
const devtools = new URL(browserWs);
const targets = await (await fetch(`http://${devtools.host}/json/list`)).json();
const page = targets.find((t) => t.type === "page");

const ws = new WebSocket(page.webSocketDebuggerUrl);
await new Promise((resolve) => ws.addEventListener("open", resolve, { once: true }));
let nextId = 0;
const pending = new Map();
const consoleLines = [];
ws.addEventListener("message", (event) => {
  const msg = JSON.parse(event.data);
  if (msg.id !== undefined && pending.has(msg.id)) {
    pending.get(msg.id)(msg);
    pending.delete(msg.id);
  } else if (msg.method === "Runtime.consoleAPICalled") {
    const text = msg.params.args.map((a) => a.value ?? a.description ?? "").join(" ");
    consoleLines.push(`console.${msg.params.type}: ${text}`);
  } else if (msg.method === "Runtime.exceptionThrown") {
    const d = msg.params.exceptionDetails;
    consoleLines.push(`exception: ${d.exception?.description ?? d.text}`);
  }
});
function send(method, params = {}) {
  const id = ++nextId;
  ws.send(JSON.stringify({ id, method, params }));
  return new Promise((resolve) => pending.set(id, resolve));
}

await send("Runtime.enable");
await send("WebAuthn.enable", { enableUI: false });
await send("WebAuthn.addVirtualAuthenticator", {
  options: {
    protocol: "ctap2",
    transport: "internal",
    hasResidentKey: true,
    hasUserVerification: true,
    isUserVerified: true,
    automaticPresenceSimulation: true,
  },
});
const run = String(Date.now());
const pageUrl =
  `http://localhost:${port}/?` + new URLSearchParams({ url, key, run }).toString();
await send("Page.navigate", { url: pageUrl });

const read = `JSON.stringify({
  done: !!document.querySelector("[data-done]"),
  tests: [...document.querySelectorAll("[data-test]")].map((e) =>
    [e.dataset.test, e.dataset.status, e.textContent]),
  page: document.body ? document.body.innerText : ""
})`;

const started = Date.now();
let shown = 0;
let state = { done: false, tests: [], page: "" };
while (Date.now() - started < timeout) {
  const answer = await send("Runtime.evaluate", { expression: read, returnByValue: true });
  if (answer.result && answer.result.result && typeof answer.result.result.value === "string") {
    state = JSON.parse(answer.result.result.value);
    for (; shown < state.tests.length; shown++) {
      const [name, status, text] = state.tests[shown];
      console.log(status === "pass" ? `ok    ${name}` : `FAIL  ${text}`);
    }
    if (state.done) break;
  }
  await new Promise((resolve) => setTimeout(resolve, 250));
}

const failed = state.tests.filter(([, status]) => status !== "pass").length;
if (!state.done) {
  console.log(`\nthe tests did not finish in ${timeout / 1000}s; the page shows:\n${state.page}`);
}
if (!state.done || failed > 0) {
  console.log(`\nthe browser's console:\n${consoleLines.join("\n") || "(nothing)"}`);
}
console.log(`\n${state.tests.length - failed} passed, ${failed} failed`);
cleanUp();
process.exit(state.done && failed === 0 ? 0 : 1);
