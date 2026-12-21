-- What the tests of the rest of supabase-js query: rows the same for
-- everyone (read only), a PostGIS column, another schema, and functions.

-- Things: names (the like and regex filters), ranges (the range filters),
-- notes that can be null (isDistinct, stripNulls, nullsFirst), and tags (a
-- referenced table, for limitIn).
create table public.things (
  id int primary key,
  name text not null,
  span int4range not null,
  note text
);

create table public.thing_tags (
  id int primary key,
  thing_id int not null references public.things,
  tag text not null
);

alter table public.things enable row level security;
alter table public.thing_tags enable row level security;
create policy "Everyone reads things" on public.things for select using (true);
create policy "Everyone reads tags" on public.thing_tags for select using (true);
grant select on public.things, public.thing_tags to anon, authenticated;

insert into public.things (id, name, span, note) values
  (1, 'apple', '[1,3)', null),
  (2, 'banana', '[3,6)', 'yellow'),
  (3, 'cherry', '[10,20)', null);

insert into public.thing_tags (id, thing_id, tag) values
  (1, 1, 'red'), (2, 1, 'round'), (3, 2, 'long');

-- Places, with a PostGIS point (geojson)
create extension if not exists postgis with schema extensions;

create table public.places (
  id int primary key,
  name text not null,
  location extensions.geometry(point, 4326) not null
);

alter table public.places enable row level security;
create policy "Everyone reads places" on public.places for select using (true);
grant select on public.places to anon, authenticated;

insert into public.places (id, name, location) values
  (1, 'null island', extensions.st_setsrid(extensions.st_makepoint(0, 0), 4326));

-- Another schema, which config.toml's [api] schemas exposes (schema)
create schema extra;
grant usage on schema extra to anon, authenticated;

create table extra.notes (id int primary key, body text not null);
alter table extra.notes enable row level security;
create policy "Everyone reads notes" on extra.notes for select using (true);
grant select on extra.notes to anon, authenticated;

insert into extra.notes (id, body) values (1, 'in another schema');

-- A request's header, as PostgREST gives it to Postgres (setHeader)
create function public.request_header(name text) returns text
  language sql stable security invoker set search_path = ''
  as $$ select current_setting('request.headers', true)::json ->> name $$;

grant execute on function public.request_header(text) to anon, authenticated;

-- A call that takes a while (abortSignal)
create function public.slow() returns int
  language sql volatile security invoker set search_path = ''
  as $$ select 1 from pg_catalog.pg_sleep(2) $$;

grant execute on function public.slow() to anon, authenticated;

-- How PostgREST was called, GET or POST (rpcWith)
create function public.request_method() returns text
  language sql stable security invoker set search_path = ''
  as $$ select current_setting('request.method', true) $$;

grant execute on function public.request_method() to anon, authenticated;

-- Buckets a signed-in user makes, changes, empties and deletes (the bucket
-- tests): their names start with made-
create policy "Signed-in users manage made- buckets" on storage.buckets
  for all to authenticated
  using (name like 'made-%') with check (name like 'made-%');

create policy "Signed-in users use made- buckets" on storage.objects
  for all to authenticated
  using (bucket_id like 'made-%') with check (bucket_id like 'made-%');

-- Query plans (explain), and a request that asks for its changes to be
-- rolled back (rollback): PostgREST allows them once these are set
alter role authenticator set pgrst.db_plan_enabled to 'true';
alter role authenticator set pgrst.db_tx_end to 'commit-allow-override';
notify pgrst, 'reload config';
