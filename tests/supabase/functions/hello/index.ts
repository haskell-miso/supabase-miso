// The tests' Edge Function: a greeting for a name ({ name }, or a JSON
// string), or 400 without one.
const cors = {
  "Access-Control-Allow-Origin": "*",
  "Access-Control-Allow-Headers": "authorization, x-client-info, apikey, content-type, x-region",
};

Deno.serve(async (req) => {
  if (req.method === "OPTIONS") return new Response("ok", { headers: cors });
  const body = await req.json().catch(() => ({}));
  const name = typeof body === "string" ? body : body?.name;
  const headers = { ...cors, "Content-Type": "application/json" };
  if (!name) {
    return new Response(JSON.stringify({ error: "no name" }), { status: 400, headers });
  }
  return new Response(JSON.stringify({ message: `Hello, ${name}!` }), { headers });
});
