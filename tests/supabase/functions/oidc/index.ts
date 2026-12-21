// An OpenID Connect issuer, for the tests of signInWithIdToken and
// linkIdentityWithIdToken: config.toml's Keycloak provider trusts the ID
// tokens it signs.  Supabase Auth reads its discovery document and its key
// at the issuer, http://kong:8000/functions/v1/oidc (inside Docker), and
// the page asks it for a token: POST { sub, email, nonce }.
//
// Its key comes from a fixed seed, so it is the same in every worker (Auth
// caches it).  It signs the tests' tokens, and nothing else.
import { createECDH, createHash } from "node:crypto";

const issuer = "http://kong:8000/functions/v1/oidc";
const audience = "supabase-miso-tests"; // config.toml's client_id

const base64url = (bytes: Uint8Array) =>
  btoa(String.fromCharCode(...bytes)).replace(/\+/g, "-").replace(/\//g, "_").replace(/=+$/, "");
const encode = (value: unknown) => base64url(new TextEncoder().encode(JSON.stringify(value)));

const secret = createHash("sha256").update("supabase-miso tests: the ID token key").digest();
const ecdh = createECDH("prime256v1");
ecdh.setPrivateKey(secret);
const point = ecdh.getPublicKey(); // 0x04, x, y
const publicKey = {
  kty: "EC",
  crv: "P-256",
  x: base64url(point.subarray(1, 33)),
  y: base64url(point.subarray(33, 65)),
};
const signingKey = await crypto.subtle.importKey(
  "jwk",
  { ...publicKey, d: base64url(secret) },
  { name: "ECDSA", namedCurve: "P-256" },
  false,
  ["sign"],
);

async function idToken({ sub, email, nonce }: { sub: string; email: string; nonce?: string }) {
  const now = Math.floor(Date.now() / 1000);
  const claims = {
    iss: issuer,
    aud: audience,
    sub,
    email,
    email_verified: true,
    iat: now,
    exp: now + 600,
    // Auth compares it with the SHA-256 of the nonce the client sends
    ...(nonce ? { nonce: createHash("sha256").update(nonce).digest("hex") } : {}),
  };
  const signed = `${encode({ alg: "ES256", typ: "JWT", kid: "tests" })}.${encode(claims)}`;
  const signature = await crypto.subtle.sign(
    { name: "ECDSA", hash: "SHA-256" },
    signingKey,
    new TextEncoder().encode(signed),
  );
  return `${signed}.${base64url(new Uint8Array(signature))}`;
}

const cors = {
  "Access-Control-Allow-Origin": "*",
  "Access-Control-Allow-Headers": "authorization, x-client-info, apikey, content-type, x-region",
};
const json = (body: unknown) =>
  new Response(JSON.stringify(body), { headers: { ...cors, "Content-Type": "application/json" } });

Deno.serve(async (req) => {
  const { pathname } = new URL(req.url);
  if (req.method === "OPTIONS") return new Response("ok", { headers: cors });
  if (pathname.endsWith("/.well-known/openid-configuration")) {
    return json({
      issuer,
      jwks_uri: `${issuer}/jwks`,
      authorization_endpoint: `${issuer}/authorize`,
      token_endpoint: `${issuer}/token`,
      response_types_supported: ["id_token"],
      subject_types_supported: ["public"],
      id_token_signing_alg_values_supported: ["ES256"],
    });
  }
  if (pathname.endsWith("/jwks")) return json({ keys: [{ ...publicKey, kid: "tests", alg: "ES256", use: "sig" }] });
  if (req.method === "POST") return json({ id_token: await idToken(await req.json()) });
  return new Response("not found", { status: 404, headers: cors });
});
