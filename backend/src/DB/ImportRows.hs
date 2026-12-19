module DB.ImportRows (
  insertRun,
  stageCandidate,
  listStaged,
  getCandidate,
  markCandidate,
  setMergeTarget,
) where

import Data.ByteString (ByteString)
import Data.Int (Int64)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime)
import qualified Hasql.Decoders as Decoders
import qualified Hasql.Encoders as Encoders
import qualified Hasql.Session as Session
import qualified Hasql.Statement as Statement
import Text.Read (readMaybe)

import DB.Pool
import Types.Core (Entry)
import Types.Id (Id (..))
import Types.Import

insertRun :: ImportRun -> Session.Session ()
insertRun = flip Session.statement stmt
  where
    stmt = Statement.Statement sql encoder Decoders.noResult True
    sql = "INSERT INTO import_runs (id, adapter, source, started_at, fetched, staged) VALUES ($1, $2, $3, $4, $5, $6)"
    encoder =
      req (unId . runId) Encoders.uuid
        <> req runAdapter Encoders.text
        <> jsonParam runSource
        <> req runStartedAt Encoders.timestamptz
        <> req (fromIntegral . runFetched :: ImportRun -> Int64) Encoders.int8
        <> req (fromIntegral . runStaged :: ImportRun -> Int64) Encoders.int8

statusText :: CandidateStatus -> Text
statusText = T.pack . show

-- Stage a candidate. A still staged candidate for the same source record is
-- replaced, so a record fetched twice is reviewed once, with the newer data.
stageCandidate :: StagedCandidate -> Session.Session ()
stageCandidate staged = do
  Session.statement staged supersede
  Session.statement staged insert
  where
    supersede = Statement.Statement supersedeSql supersedeEncoder Decoders.noResult True
    supersedeSql = "DELETE FROM staged_candidates WHERE adapter = $1 AND source_id = $2 AND status = 'CandidateStaged'"
    supersedeEncoder = req stagedAdapter Encoders.text <> req stagedSourceId Encoders.text
    insert = Statement.Statement insertSql insertEncoder Decoders.noResult True
    insertSql =
      "INSERT INTO staged_candidates (id, run_id, adapter, source_id, kind, fields, tags, raw, status, merge_target) \
      \VALUES ($1, $2, $3, $4, $5, $6, $7, $8, $9, $10)"
    insertEncoder =
      req (unId . stagedId) Encoders.uuid
        <> req (unId . stagedRun) Encoders.uuid
        <> req stagedAdapter Encoders.text
        <> req stagedSourceId Encoders.text
        <> jsonParam stagedKind
        <> jsonParam stagedFields
        <> jsonParam stagedTags
        <> req stagedRaw Encoders.jsonb
        <> req (statusText . stagedStatus) Encoders.text
        <> opt (fmap unId . stagedMergeTarget) Encoders.uuid

columns :: ByteString
columns = "id, run_id, adapter, source_id, kind, fields, tags, raw, status, merge_target"

row :: Decoders.Row StagedCandidate
row =
  StagedCandidate
    <$> (Id <$> col Decoders.uuid)
    <*> (Id <$> col Decoders.uuid)
    <*> col Decoders.text
    <*> col Decoders.text
    <*> jsonColumn
    <*> jsonColumn
    <*> jsonColumn
    <*> col Decoders.jsonb
    <*> col (Decoders.refine parse Decoders.text)
    <*> (fmap Id <$> colMaybe Decoders.uuid)
  where
    parse t = maybe (Left ("Unknown candidate status " <> t)) Right (readMaybe (T.unpack t))

listStaged :: Session.Session [StagedCandidate]
listStaged = Session.statement () stmt
  where
    stmt = Statement.Statement sql Encoders.noParams (Decoders.rowList row) True
    sql = "SELECT " <> columns <> " FROM staged_candidates WHERE status = 'CandidateStaged' ORDER BY adapter, source_id"

getCandidate :: Id Candidate -> Session.Session (Maybe StagedCandidate)
getCandidate = flip Session.statement stmt
  where
    stmt = Statement.Statement sql (req unId Encoders.uuid) (Decoders.rowMaybe row) True
    sql = "SELECT " <> columns <> " FROM staged_candidates WHERE id = $1"

markCandidate :: Id Candidate -> CandidateStatus -> UTCTime -> Session.Session ()
markCandidate candidate status now = Session.statement (candidate, status, now) stmt
  where
    stmt = Statement.Statement sql encoder Decoders.noResult True
    sql = "UPDATE staged_candidates SET status = $2, decided_at = $3 WHERE id = $1"
    encoder =
      req (\(c, _, _) -> unId c) Encoders.uuid
        <> req (\(_, s, _) -> statusText s) Encoders.text
        <> req (\(_, _, t) -> t) Encoders.timestamptz

setMergeTarget :: Id Candidate -> Id Entry -> Session.Session ()
setMergeTarget candidate entry = Session.statement (candidate, entry) stmt
  where
    stmt = Statement.Statement sql encoder Decoders.noResult True
    sql = "UPDATE staged_candidates SET merge_target = $2 WHERE id = $1"
    encoder = req (unId . fst) Encoders.uuid <> req (unId . snd) Encoders.uuid
