module Effect.ImportStore (
  ImportStore (..),
  saveRun,
  listStaged,
  getCandidate,
  markCandidate,
  setMergeTarget,
  runImportStoreIO,
) where

import Data.Foldable (traverse_)
import Data.Time (UTCTime)
import Effectful
import Effectful.Dispatch.Dynamic

import qualified DB.ImportRows as DB
import DB.Pool (DBPool, runSession, runTransaction)
import Types.Core (Entry)
import Types.Id (Id)
import Types.Import

data ImportStore :: Effect where
  SaveRun :: ImportRun -> [StagedCandidate] -> ImportStore m ()
  ListStaged :: ImportStore m [StagedCandidate]
  GetCandidate :: Id Candidate -> ImportStore m (Maybe StagedCandidate)
  MarkCandidate :: Id Candidate -> CandidateStatus -> UTCTime -> ImportStore m ()
  SetMergeTarget :: Id Candidate -> Id Entry -> ImportStore m ()

type instance DispatchOf ImportStore = Dynamic

-- Record a run together with the candidates it staged.
saveRun :: (ImportStore :> es) => ImportRun -> [StagedCandidate] -> Eff es ()
saveRun run candidates = send (SaveRun run candidates)

listStaged :: (ImportStore :> es) => Eff es [StagedCandidate]
listStaged = send ListStaged

getCandidate :: (ImportStore :> es) => Id Candidate -> Eff es (Maybe StagedCandidate)
getCandidate = send . GetCandidate

markCandidate :: (ImportStore :> es) => Id Candidate -> CandidateStatus -> UTCTime -> Eff es ()
markCandidate candidate status now = send (MarkCandidate candidate status now)

setMergeTarget :: (ImportStore :> es) => Id Candidate -> Id Entry -> Eff es ()
setMergeTarget candidate entry = send (SetMergeTarget candidate entry)

runImportStoreIO :: (IOE :> es) => DBPool -> Eff (ImportStore : es) a -> Eff es a
runImportStoreIO pool = interpret $ \_ -> \case
  SaveRun run candidates ->
    liftIO (runTransaction pool (DB.insertRun run >> traverse_ DB.stageCandidate candidates))
  ListStaged -> liftIO (runSession pool DB.listStaged)
  GetCandidate candidate -> liftIO (runSession pool (DB.getCandidate candidate))
  MarkCandidate candidate status now -> liftIO (runSession pool (DB.markCandidate candidate status now))
  SetMergeTarget candidate entry -> liftIO (runSession pool (DB.setMergeTarget candidate entry))
