module DB.EventLog (
  appendEvents,
  loadEvents,
  historyFor,
) where

import Data.Aeson (toJSON)
import Data.Int (Int64)
import Data.Time (UTCTime)
import Data.Traversable (for)
import Data.UUID (UUID)
import qualified Hasql.Decoders as Decoders
import qualified Hasql.Encoders as Encoders
import qualified Hasql.Session as Session
import qualified Hasql.Statement as Statement

import DB.Pool
import Types.Events
import Types.Json (RawJson (..))

-- Append events in order and return the log position of each. The caller
-- runs this inside one transaction, so a batch is in the log whole or not
-- at all.
appendEvents :: UTCTime -> [DomainEvent] -> Session.Session [Int64]
appendEvents now events = for events $ \event -> Session.statement (now, event) insertStmt

insertStmt :: Statement.Statement (UTCTime, DomainEvent) Int64
insertStmt = Statement.Statement sql encoder (Decoders.singleRow (col Decoders.int8)) True
  where
    sql =
      "INSERT INTO domain_events (type, aggregate_id, payload, occurred_at) \
      \VALUES ($1, $2, $3, $4) RETURNING seq"
    encoder =
      req (fst . eventMeta . snd) Encoders.text
        <> req (snd . eventMeta . snd) Encoders.uuid
        <> req (toJSON . snd) Encoders.jsonb
        <> req fst Encoders.timestamptz

-- The log in order, up to and including a position when one is given.
loadEvents :: Maybe Int64 -> Session.Session [(Int64, DomainEvent)]
loadEvents upTo = Session.statement upTo stmt
  where
    stmt = Statement.Statement sql (opt id Encoders.int8) (Decoders.rowList row) True
    sql =
      "SELECT seq, payload FROM domain_events \
      \WHERE ($1::bigint IS NULL OR seq <= $1) ORDER BY seq"
    row = (,) <$> col Decoders.int8 <*> jsonColumn

historyFor :: UUID -> Session.Session [EventRecord]
historyFor aggregate = Session.statement aggregate stmt
  where
    stmt = Statement.Statement sql (req id Encoders.uuid) (Decoders.rowList row) True
    sql =
      "SELECT seq, type, aggregate_id, payload, occurred_at FROM domain_events \
      \WHERE aggregate_id = $1 ORDER BY seq DESC"
    row =
      EventRecord
        <$> col Decoders.int8
        <*> col Decoders.text
        <*> col Decoders.uuid
        <*> (RawJson <$> col Decoders.jsonb)
        <*> col Decoders.timestamptz
