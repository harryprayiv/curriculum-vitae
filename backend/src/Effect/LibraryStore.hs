module Effect.LibraryStore (
  LibraryStore (..),
  readLibrary,
  commit,
  libraryAt,
  history,
  LibraryCell,
  newLibraryCell,
  runLibraryStoreIO,
  runLibraryStorePure,
) where

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar, readMVar)
import qualified Data.List as List
import Data.Int (Int64)
import Data.Time (getCurrentTime)
import Data.UUID (UUID)
import Effectful
import Effectful.Dispatch.Dynamic
import Effectful.State.Static.Local

import DB.EventLog (appendEvents, historyFor, loadEvents)
import DB.Pool (DBPool, runSession, runTransaction)
import Domain.Decide (Refusal, decideAll, seedEvents)
import Domain.Library (Library, apply, applyAll, emptyLibrary)
import Infrastructure.Broadcast (Broadcaster, publish)
import Types.Api (Changed (..))
import Types.Compose (Template)
import Types.Events (DomainEvent, EventRecord, eventMeta)
import Types.Id (Id (..))
import Data.UUID.V4 (nextRandom)

-- The event log and its current-state projection, as one capability.
--
--   ReadLibrary  the projection and the log position it reflects
--   Commit       propose a batch of commands; all are appended or none
--   LibraryAt    the projection as it was at an earlier position
--   History      the events of one aggregate, newest first
data LibraryStore :: Effect where
  ReadLibrary :: LibraryStore m (Int64, Library)
  Commit :: [DomainEvent] -> LibraryStore m (Either [Refusal] Int64)
  LibraryAt :: Int64 -> LibraryStore m Library
  History :: UUID -> LibraryStore m [EventRecord]

type instance DispatchOf LibraryStore = Dynamic

readLibrary :: (LibraryStore :> es) => Eff es (Int64, Library)
readLibrary = send ReadLibrary

commit :: (LibraryStore :> es) => [DomainEvent] -> Eff es (Either [Refusal] Int64)
commit = send . Commit

libraryAt :: (LibraryStore :> es) => Int64 -> Eff es Library
libraryAt = send . LibraryAt

history :: (LibraryStore :> es) => UUID -> Eff es [EventRecord]
history = send . History

-- The in-memory projection with the position of the last event applied.
-- The MVar is also the write lock: one Commit decides, appends and applies
-- at a time, so a decision is never made against a stale library.
type LibraryCell = MVar (Int64, Library)

-- Build the projection by replaying the whole log. An empty log is seeded
-- first, so the default register always exists.
newLibraryCell :: DBPool -> IO LibraryCell
newLibraryCell pool = do
  stored <- runSession pool (loadEvents Nothing)
  events <-
    if null stored
      then do
        general <- Id <$> nextRandom
        now <- getCurrentTime
        let seeds = seedEvents general
        positions <- runTransaction pool (appendEvents now seeds)
        pure (zip positions seeds)
      else pure stored
  newMVar (replay events)

replay :: [(Int64, DomainEvent)] -> (Int64, Library)
replay = List.foldl' (\(_, lib) (position, event) -> (position, apply event lib)) (0, emptyLibrary)

runLibraryStoreIO ::
  (IOE :> es) =>
  DBPool ->
  LibraryCell ->
  [Template] ->
  Broadcaster Changed ->
  Eff (LibraryStore : es) a ->
  Eff es a
runLibraryStoreIO pool cell templates broadcaster = interpret $ \_ -> \case
  ReadLibrary -> liftIO (readMVar cell)
  Commit [] -> liftIO (Right . fst <$> readMVar cell)
  Commit commands -> liftIO $ do
    outcome <- modifyMVar cell $ \current@(position, lib) ->
      case decideAll templates lib commands of
        Left refusals -> pure (current, Left refusals)
        Right lib' -> do
          now <- getCurrentTime
          positions <- runTransaction pool (appendEvents now commands)
          let position' = List.foldl' max position positions
          pure ((position', lib'), Right position')
    case outcome of
      Right position -> publish broadcaster (Changed position (map (fst . eventMeta) commands))
      Left _ -> pure ()
    pure outcome
  LibraryAt position -> liftIO (snd . replay <$> runSession pool (loadEvents (Just position)))
  History aggregate -> liftIO (runSession pool (historyFor aggregate))

-- An in-memory store for tests. The position counts events.
runLibraryStorePure ::
  [Template] ->
  [DomainEvent] ->
  Eff (LibraryStore : es) a ->
  Eff es (a, [DomainEvent])
runLibraryStorePure templates initial = reinterpret (runState initial) $ \_ -> \case
  ReadLibrary -> gets current
  Commit commands -> do
    events <- get
    case decideAll templates (applyAll events emptyLibrary) commands of
      Left refusals -> pure (Left refusals)
      Right _ -> do
        put (events <> commands)
        pure (Right (fromIntegral (length events + length commands)))
  LibraryAt position -> gets (\events -> applyAll (take (fromIntegral position) events) emptyLibrary)
  History _ -> pure []
  where
    current :: [DomainEvent] -> (Int64, Library)
    current events = (fromIntegral (length events), applyAll events emptyLibrary)
