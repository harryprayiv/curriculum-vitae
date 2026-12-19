module DB.SnapshotRows (
  TokenRow (..),
  SnapshotRow (..),
  insertSnapshot,
  listSnapshots,
  getSnapshot,
  getPdf,
  insertToken,
  revokeToken,
  getToken,
  tokensFor,
  allTokens,
) where

import Data.ByteString (ByteString)
import Data.Int (Int64)
import Data.Text (Text)
import Data.Time (UTCTime)
import qualified Hasql.Decoders as Decoders
import qualified Hasql.Encoders as Encoders
import qualified Hasql.Session as Session
import qualified Hasql.Statement as Statement

import DB.Pool
import Types.Compose (RenderOverride, ResolvedDocument)
import Types.Id (Id (..))
import Types.Publish (ShareToken, Snapshot)

data TokenRow = TokenRow
  { tokenRowId :: Id ShareToken
  , tokenRowSnapshot :: Id Snapshot
  , tokenRowIssuedAt :: UTCTime
  , tokenRowRevokedAt :: Maybe UTCTime
  }
  deriving stock (Eq, Show)

data SnapshotRow = SnapshotRow
  { snapshotRowId :: Id Snapshot
  , snapshotRowDocument :: ResolvedDocument
  , snapshotRowProfileName :: Text
  , snapshotRowTargetName :: Text
  , snapshotRowOverride :: RenderOverride
  , snapshotRowPosition :: Int64
  , snapshotRowPublishedAt :: UTCTime
  }
  deriving stock (Eq, Show)

insertSnapshot :: SnapshotRow -> ByteString -> Session.Session ()
insertSnapshot row pdf = Session.statement (row, pdf) stmt
  where
    stmt = Statement.Statement sql encoder Decoders.noResult True
    sql =
      "INSERT INTO snapshots (id, profile_name, target_name, document, override, position, pdf, published_at) \
      \VALUES ($1, $2, $3, $4, $5, $6, $7, $8)"
    encoder =
      req (unId . snapshotRowId . fst) Encoders.uuid
        <> req (snapshotRowProfileName . fst) Encoders.text
        <> req (snapshotRowTargetName . fst) Encoders.text
        <> jsonParam (snapshotRowDocument . fst)
        <> jsonParam (snapshotRowOverride . fst)
        <> req (snapshotRowPosition . fst) Encoders.int8
        <> req snd Encoders.bytea
        <> req (snapshotRowPublishedAt . fst) Encoders.timestamptz

snapshotColumns :: ByteString
snapshotColumns = "id, document, profile_name, target_name, override, position, published_at"

snapshotRow :: Decoders.Row SnapshotRow
snapshotRow =
  SnapshotRow
    <$> (Id <$> col Decoders.uuid)
    <*> jsonColumn
    <*> col Decoders.text
    <*> col Decoders.text
    <*> jsonColumn
    <*> col Decoders.int8
    <*> col Decoders.timestamptz

listSnapshots :: Session.Session [SnapshotRow]
listSnapshots = Session.statement () stmt
  where
    stmt = Statement.Statement sql Encoders.noParams (Decoders.rowList snapshotRow) True
    sql = "SELECT " <> snapshotColumns <> " FROM snapshots ORDER BY published_at DESC"

getSnapshot :: Id Snapshot -> Session.Session (Maybe SnapshotRow)
getSnapshot = flip Session.statement stmt
  where
    stmt = Statement.Statement sql (req unId Encoders.uuid) (Decoders.rowMaybe snapshotRow) True
    sql = "SELECT " <> snapshotColumns <> " FROM snapshots WHERE id = $1"

getPdf :: Id Snapshot -> Session.Session (Maybe ByteString)
getPdf = flip Session.statement stmt
  where
    stmt = Statement.Statement sql (req unId Encoders.uuid) (Decoders.rowMaybe (col Decoders.bytea)) True
    sql = "SELECT pdf FROM snapshots WHERE id = $1"

tokenRow :: Decoders.Row TokenRow
tokenRow =
  TokenRow
    <$> (Id <$> col Decoders.uuid)
    <*> (Id <$> col Decoders.uuid)
    <*> col Decoders.timestamptz
    <*> colMaybe Decoders.timestamptz

insertToken :: TokenRow -> Session.Session ()
insertToken = flip Session.statement stmt
  where
    stmt = Statement.Statement sql encoder Decoders.noResult True
    sql = "INSERT INTO share_tokens (id, snapshot_id, issued_at, revoked_at) VALUES ($1, $2, $3, $4)"
    encoder =
      req (unId . tokenRowId) Encoders.uuid
        <> req (unId . tokenRowSnapshot) Encoders.uuid
        <> req tokenRowIssuedAt Encoders.timestamptz
        <> opt tokenRowRevokedAt Encoders.timestamptz

-- Set revoked_at once. Revoking an already revoked token changes nothing
-- and keeps the first time.
revokeToken :: Id ShareToken -> UTCTime -> Session.Session ()
revokeToken token now = Session.statement (token, now) stmt
  where
    stmt = Statement.Statement sql encoder Decoders.noResult True
    sql = "UPDATE share_tokens SET revoked_at = $2 WHERE id = $1 AND revoked_at IS NULL"
    encoder = req (unId . fst) Encoders.uuid <> req snd Encoders.timestamptz

getToken :: Id ShareToken -> Session.Session (Maybe TokenRow)
getToken = flip Session.statement stmt
  where
    stmt = Statement.Statement sql (req unId Encoders.uuid) (Decoders.rowMaybe tokenRow) True
    sql = "SELECT id, snapshot_id, issued_at, revoked_at FROM share_tokens WHERE id = $1"

tokensFor :: Id Snapshot -> Session.Session [TokenRow]
tokensFor = flip Session.statement stmt
  where
    stmt = Statement.Statement sql (req unId Encoders.uuid) (Decoders.rowList tokenRow) True
    sql = "SELECT id, snapshot_id, issued_at, revoked_at FROM share_tokens WHERE snapshot_id = $1 ORDER BY issued_at"

allTokens :: Session.Session [TokenRow]
allTokens = Session.statement () stmt
  where
    stmt = Statement.Statement sql Encoders.noParams (Decoders.rowList tokenRow) True
    sql = "SELECT id, snapshot_id, issued_at, revoked_at FROM share_tokens ORDER BY issued_at"
