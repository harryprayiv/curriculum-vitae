module DB.Schema (
  createTables,
) where

import Data.ByteString (ByteString)
import Data.Foldable (traverse_)
import qualified Hasql.Session as Session

import DB.Pool (DBPool, ddl, runSession)

-- Create everything that is missing. Safe to run at every start.
--
-- domain_events is the source of truth for the library. It has rules that
-- turn UPDATE and DELETE into no-ops, so the log is append-only even for a
-- session connected as the owning role. snapshots has the same rules.
-- share_tokens and applications are rows that change in exactly two ways:
-- a token gains a revoked_at, and an application changes status,
-- attachments or notes; every status change is also a row in
-- application_transitions.
--
-- user_id columns are unused. They are where a user would attach if this
-- ever served more than one person.
createTables :: DBPool -> IO ()
createTables pool = runSession pool (traverse_ (\sql -> Session.statement () (ddl sql)) statements)

statements :: [ByteString]
statements =
  [ "CREATE TABLE IF NOT EXISTS domain_events (\
    \  seq          BIGSERIAL   PRIMARY KEY,\
    \  type         TEXT        NOT NULL,\
    \  aggregate_id UUID        NOT NULL,\
    \  user_id      UUID,\
    \  payload      JSONB       NOT NULL,\
    \  occurred_at  TIMESTAMPTZ NOT NULL\
    \)"
  , "CREATE INDEX IF NOT EXISTS idx_domain_events_aggregate ON domain_events (aggregate_id, seq)"
  , noChange "domain_events" "UPDATE"
  , noChange "domain_events" "DELETE"
  , "CREATE TABLE IF NOT EXISTS snapshots (\
    \  id           UUID        PRIMARY KEY,\
    \  user_id      UUID,\
    \  profile_name TEXT        NOT NULL,\
    \  target_name  TEXT        NOT NULL,\
    \  document     JSONB       NOT NULL,\
    \  override     JSONB       NOT NULL,\
    \  position     BIGINT      NOT NULL,\
    \  pdf          BYTEA       NOT NULL,\
    \  published_at TIMESTAMPTZ NOT NULL\
    \)"
  , noChange "snapshots" "UPDATE"
  , noChange "snapshots" "DELETE"
  , "CREATE TABLE IF NOT EXISTS share_tokens (\
    \  id          UUID        PRIMARY KEY,\
    \  snapshot_id UUID        NOT NULL REFERENCES snapshots (id),\
    \  issued_at   TIMESTAMPTZ NOT NULL,\
    \  revoked_at  TIMESTAMPTZ\
    \)"
  , "CREATE INDEX IF NOT EXISTS idx_share_tokens_snapshot ON share_tokens (snapshot_id)"
  , "CREATE TABLE IF NOT EXISTS applications (\
    \  id              UUID        PRIMARY KEY,\
    \  user_id         UUID,\
    \  company         TEXT        NOT NULL,\
    \  role            TEXT        NOT NULL,\
    \  applied_on      DATE        NOT NULL,\
    \  notes           TEXT,\
    \  status          TEXT        NOT NULL,\
    \  resume_snapshot UUID        REFERENCES snapshots (id),\
    \  letter_snapshot UUID        REFERENCES snapshots (id),\
    \  created_at      TIMESTAMPTZ NOT NULL\
    \)"
  , "CREATE TABLE IF NOT EXISTS application_transitions (\
    \  seq            BIGSERIAL   PRIMARY KEY,\
    \  application_id UUID        NOT NULL REFERENCES applications (id),\
    \  from_status    TEXT        NOT NULL,\
    \  to_status      TEXT        NOT NULL,\
    \  at             TIMESTAMPTZ NOT NULL\
    \)"
  , "CREATE TABLE IF NOT EXISTS import_runs (\
    \  id         UUID        PRIMARY KEY,\
    \  adapter    TEXT        NOT NULL,\
    \  source     JSONB       NOT NULL,\
    \  started_at TIMESTAMPTZ NOT NULL,\
    \  fetched    BIGINT      NOT NULL,\
    \  staged     BIGINT      NOT NULL\
    \)"
  , "CREATE TABLE IF NOT EXISTS staged_candidates (\
    \  id           UUID        PRIMARY KEY,\
    \  run_id       UUID        NOT NULL REFERENCES import_runs (id),\
    \  adapter      TEXT        NOT NULL,\
    \  source_id    TEXT        NOT NULL,\
    \  kind         JSONB       NOT NULL,\
    \  fields       JSONB       NOT NULL,\
    \  tags         JSONB       NOT NULL,\
    \  raw          JSONB       NOT NULL,\
    \  status       TEXT        NOT NULL,\
    \  merge_target UUID,\
    \  decided_at   TIMESTAMPTZ\
    \)"
  , "CREATE INDEX IF NOT EXISTS idx_staged_candidates_source ON staged_candidates (adapter, source_id, status)"
  ]

noChange :: ByteString -> ByteString -> ByteString
noChange table verb =
  "DO $$ BEGIN \
  \  IF NOT EXISTS (SELECT 1 FROM pg_rules WHERE tablename = '"
    <> table
    <> "' AND rulename = '"
    <> ruleName
    <> "') THEN \
       \    CREATE RULE "
    <> ruleName
    <> " AS ON "
    <> verb
    <> " TO "
    <> table
    <> " DO INSTEAD NOTHING; \
       \  END IF; \
       \END $$"
  where
    ruleName = table <> "_no_" <> (if verb == "UPDATE" then "update" else "delete")
