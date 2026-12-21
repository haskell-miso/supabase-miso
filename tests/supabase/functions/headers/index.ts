// The tests' Edge Function for Edge.setAuth: the Authorization header it
// was called with.
const cors = {
  "Access-Control-Allow-Origin": "*",
  "Access-Control-Allow-Headers": "authorization, x-client-info, apikey, content-type, x-region",
};

Deno.serve((req) => {
  if (req.method === "OPTIONS") return new Response("ok", { headers: cors });
  const authorization = req.headers.get("authorization");
  return new Response(JSON.stringify({ authorization }), {
    headers: { ...cors, "Content-Type": "application/json" },
  });
});
