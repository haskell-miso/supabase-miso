-- A todo's version goes up at each update, so the example app (app/Main.hs)
-- can tell a later state of a todo from an earlier one that comes after it
-- (Realtime's news of an update can come after the next update's answer).
alter table public.todos add column version integer not null default 1;

create function public.todos_next_version() returns trigger
  language plpgsql set search_path = '' as $$
begin
  new.version := old.version + 1;
  return new;
end;
$$;

create trigger todos_next_version before update on public.todos
  for each row execute function public.todos_next_version();
