module Effect.SnapshotStore (
  SnapshotStore (..),
  saveSnapshot,
  listSnapshotRows,
  getSnapshotRow,
  getSnapshotPdf,
  addToken,
  revokeTokenAt,
  getTokenRow,
  tokenRowsFor,
  allTokenRows,
  runSnapshotStoreIO,
) where

import Data.ByteString (ByteString)
import Data.Time (UTCTime)
import Effectful
import Effectful.Dispatch.Dynamic

import qualified DB.SnapshotRows as DB
import DB.Pool (DBPool, runSession, runTransaction)
import DB.SnapshotRows (SnapshotRow, TokenRow)
import Types.Id (Id)
import Types.Publish (ShareToken, Snapshot)

data SnapshotStore :: Effect where
  SaveSnapshot :: SnapshotRow -> ByteString -> TokenRow -> SnapshotStore m ()
  ListSnapshotRows :: SnapshotStore m [SnapshotRow]
  GetSnapshotRow :: Id Snapshot -> SnapshotStore m (Maybe SnapshotRow)
  GetSnapshotPdf :: Id Snapshot -> SnapshotStore m (Maybe ByteString)
  AddToken :: TokenRow -> SnapshotStore m ()
  RevokeTokenAt :: Id ShareToken -> UTCTime -> SnapshotStore m ()
  GetTokenRow :: Id ShareToken -> SnapshotStore m (Maybe TokenRow)
  TokenRowsFor :: Id Snapshot -> SnapshotStore m [TokenRow]
  AllTokenRows :: SnapshotStore m [TokenRow]

type instance DispatchOf SnapshotStore = Dynamic

-- Store a snapshot, its PDF and its first share token together.
saveSnapshot :: (SnapshotStore :> es) => SnapshotRow -> ByteString -> TokenRow -> Eff es ()
saveSnapshot row pdf token = send (SaveSnapshot row pdf token)

listSnapshotRows :: (SnapshotStore :> es) => Eff es [SnapshotRow]
listSnapshotRows = send ListSnapshotRows

getSnapshotRow :: (SnapshotStore :> es) => Id Snapshot -> Eff es (Maybe SnapshotRow)
getSnapshotRow = send . GetSnapshotRow

getSnapshotPdf :: (SnapshotStore :> es) => Id Snapshot -> Eff es (Maybe ByteString)
getSnapshotPdf = send . GetSnapshotPdf

addToken :: (SnapshotStore :> es) => TokenRow -> Eff es ()
addToken = send . AddToken

revokeTokenAt :: (SnapshotStore :> es) => Id ShareToken -> UTCTime -> Eff es ()
revokeTokenAt token now = send (RevokeTokenAt token now)

getTokenRow :: (SnapshotStore :> es) => Id ShareToken -> Eff es (Maybe TokenRow)
getTokenRow = send . GetTokenRow

tokenRowsFor :: (SnapshotStore :> es) => Id Snapshot -> Eff es [TokenRow]
tokenRowsFor = send . TokenRowsFor

allTokenRows :: (SnapshotStore :> es) => Eff es [TokenRow]
allTokenRows = send AllTokenRows

runSnapshotStoreIO :: (IOE :> es) => DBPool -> Eff (SnapshotStore : es) a -> Eff es a
runSnapshotStoreIO pool = interpret $ \_ -> \case
  SaveSnapshot row pdf token -> liftIO (runTransaction pool (DB.insertSnapshot row pdf >> DB.insertToken token))
  ListSnapshotRows -> liftIO (runSession pool DB.listSnapshots)
  GetSnapshotRow snapshot -> liftIO (runSession pool (DB.getSnapshot snapshot))
  GetSnapshotPdf snapshot -> liftIO (runSession pool (DB.getPdf snapshot))
  AddToken token -> liftIO (runSession pool (DB.insertToken token))
  RevokeTokenAt token now -> liftIO (runSession pool (DB.revokeToken token now))
  GetTokenRow token -> liftIO (runSession pool (DB.getToken token))
  TokenRowsFor snapshot -> liftIO (runSession pool (DB.tokensFor snapshot))
  AllTokenRows -> liftIO (runSession pool DB.allTokens)
