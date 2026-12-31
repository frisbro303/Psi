create table public.ops_log (
  seq bigint generated always as identity,
  id uuid primary key,
  user_id uuid not null default auth.uid() references auth.users (id) on delete cascade,
  created_at timestamptz not null,
  entry jsonb not null
);

create index ops_log_user_seq on public.ops_log (user_id, seq);

alter table public.ops_log enable row level security;

create policy "read own ops" on public.ops_log
  for select to authenticated
  using ((select auth.uid()) = user_id);

create policy "add own ops" on public.ops_log
  for insert to authenticated
  with check ((select auth.uid()) = user_id);

grant select, insert on public.ops_log to authenticated;
