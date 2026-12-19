module DB.ApplicationRows (
  insertApplication,
  listApplications,
  getApplication,
  setAttachment,
  setNotes,
  recordTransition,
) where

import Data.ByteString (ByteString)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime)
import Data.Traversable (for)
import qualified Hasql.Decoders as Decoders
import qualified Hasql.Encoders as Encoders
import qualified Hasql.Session as Session
import qualified Hasql.Statement as Statement
import Text.Read (readMaybe)

import DB.Pool
import Types.Id (Id (..))
import Types.Publish

statusValue :: Decoders.Value ApplicationStatus
statusValue = Decoders.refine parse Decoders.text
  where
    parse t = maybe (Left ("Unknown application status " <> t)) Right (readMaybe (T.unpack t))

statusText :: ApplicationStatus -> Text
statusText = T.pack . show

insertApplication :: Application -> UTCTime -> Session.Session ()
insertApplication application now = Session.statement (application, now) stmt
  where
    stmt = Statement.Statement sql encoder Decoders.noResult True
    sql =
      "INSERT INTO applications (id, company, role, applied_on, notes, status, resume_snapshot, letter_snapshot, created_at) \
      \VALUES ($1, $2, $3, $4, $5, $6, $7, $8, $9)"
    encoder =
      req (unId . applicationId . fst) Encoders.uuid
        <> req (applicationCompany . fst) Encoders.text
        <> req (applicationRole . fst) Encoders.text
        <> req (applicationDate . fst) Encoders.date
        <> opt (applicationNotes . fst) Encoders.text
        <> req (statusText . applicationStatus . fst) Encoders.text
        <> opt (fmap unId . applicationResume . fst) Encoders.uuid
        <> opt (fmap unId . applicationLetter . fst) Encoders.uuid
        <> req snd Encoders.timestamptz

columns :: ByteString
columns = "id, company, role, applied_on, notes, status, resume_snapshot, letter_snapshot"

-- The row without its history; the history is read separately.
applicationRow :: Decoders.Row Application
applicationRow =
  Application
    <$> (Id <$> col Decoders.uuid)
    <*> col Decoders.text
    <*> col Decoders.text
    <*> col Decoders.date
    <*> colMaybe Decoders.text
    <*> col statusValue
    <*> (fmap Id <$> colMaybe Decoders.uuid)
    <*> (fmap Id <$> colMaybe Decoders.uuid)
    <*> pure []

historyOf :: Id Application -> Session.Session [StatusChange]
historyOf = flip Session.statement stmt
  where
    stmt = Statement.Statement sql (req unId Encoders.uuid) (Decoders.rowList row) True
    sql = "SELECT from_status, to_status, at FROM application_transitions WHERE application_id = $1 ORDER BY seq"
    row = StatusChange <$> col statusValue <*> col statusValue <*> col Decoders.timestamptz

withHistory :: Application -> Session.Session Application
withHistory application = do
  history <- historyOf (applicationId application)
  pure application {applicationHistory = history}

listApplications :: Session.Session [Application]
listApplications = do
  rows <- Session.statement () stmt
  for rows withHistory
  where
    stmt = Statement.Statement sql Encoders.noParams (Decoders.rowList applicationRow) True
    sql = "SELECT " <> columns <> " FROM applications ORDER BY applied_on DESC, created_at DESC"

getApplication :: Id Application -> Session.Session (Maybe Application)
getApplication application = do
  row <- Session.statement application stmt
  traverse withHistory row
  where
    stmt = Statement.Statement sql (req unId Encoders.uuid) (Decoders.rowMaybe applicationRow) True
    sql = "SELECT " <> columns <> " FROM applications WHERE id = $1"

setAttachment :: Id Application -> Attachment -> Session.Session ()
setAttachment application attachment = Session.statement (application, attachment) stmt
  where
    stmt = Statement.Statement sql encoder Decoders.noResult True
    sql = "UPDATE applications SET resume_snapshot = $2, letter_snapshot = $3 WHERE id = $1"
    encoder =
      req (unId . fst) Encoders.uuid
        <> opt (fmap unId . attachResume . snd) Encoders.uuid
        <> opt (fmap unId . attachLetter . snd) Encoders.uuid

setNotes :: Id Application -> Maybe Text -> Session.Session ()
setNotes application notes = Session.statement (application, notes) stmt
  where
    stmt = Statement.Statement sql encoder Decoders.noResult True
    sql = "UPDATE applications SET notes = $2 WHERE id = $1"
    encoder = req (unId . fst) Encoders.uuid <> opt snd Encoders.text

-- Change the status and record the change with its time. The caller runs
-- this in a transaction.
recordTransition :: Id Application -> StatusChange -> Session.Session ()
recordTransition application change = do
  Session.statement (application, change) update
  Session.statement (application, change) insert
  where
    update = Statement.Statement updateSql updateEncoder Decoders.noResult True
    updateSql = "UPDATE applications SET status = $2 WHERE id = $1"
    updateEncoder = req (unId . fst) Encoders.uuid <> req (statusText . changeTo . snd) Encoders.text
    insert = Statement.Statement insertSql insertEncoder Decoders.noResult True
    insertSql = "INSERT INTO application_transitions (application_id, from_status, to_status, at) VALUES ($1, $2, $3, $4)"
    insertEncoder =
      req (unId . fst) Encoders.uuid
        <> req (statusText . changeFrom . snd) Encoders.text
        <> req (statusText . changeTo . snd) Encoders.text
        <> req (changeAt . snd) Encoders.timestamptz
