module Service.RunImports (
  runImport,
  listCandidates,
  decideCandidate,
) where

import Control.Monad (replicateM)
import qualified Data.Map.Strict as Map
import Effectful

import Domain.Decide (refusalText)
import Domain.ImportDiff
import Domain.Library
import Effect.Clock
import Effect.GenUUID
import Effect.ImportStore
import Effect.LibraryStore
import Effect.SourceFetch
import Service.Error
import Types.Core
import Types.Id (Id)
import Types.Import

-- Run an adapter and stage what it found. A record already linked to an
-- Entry is staged only when the diff has something to review, that is a
-- source change or a conflict. Nothing in the library changes here.
runImport ::
  (SourceFetch :> es, ImportStore :> es, LibraryStore :> es, Clock :> es, GenUUID :> es) =>
  SourceSpec ->
  Eff es (Either ServiceError ImportRun)
runImport spec = do
  fetched <- fetchRecords spec
  case fetched of
    -- A paste the user sent is refused as input. Every other adapter
    -- reads a remote service or files, and its failure is upstream.
    Left reason -> pure . Left $ case spec of
      ImdbPasteSource {} -> Refused [reason]
      _ -> Upstream reason
    Right records -> do
      (_, lib) <- readLibrary
      run <- nextId
      now <- currentTime
      staged <- mapM (stage run) records
      let worth candidate = case candidateMatch (viewCandidate lib candidate) of
            NewItem -> True
            LinkedItem _ diff -> needsReview diff
          kept = filter worth staged
          record =
            ImportRun
              { runId = run
              , runAdapter = sourceAdapter spec
              , runSource = spec
              , runStartedAt = now
              , runFetched = length records
              , runStaged = length kept
              }
      saveRun record kept
      pure (Right record)
  where
    stage run raw = do
      candidate <- nextId
      pure
        StagedCandidate
          { stagedId = candidate
          , stagedRun = run
          , stagedAdapter = sourceAdapter spec
          , stagedSourceId = rawSourceId raw
          , stagedKind = rawKind raw
          , stagedFields = rawFields raw
          , stagedTags = rawTags raw
          , stagedRaw = rawJson raw
          , stagedStatus = CandidateStaged
          , stagedMergeTarget = Nothing
          }

listCandidates :: (ImportStore :> es, LibraryStore :> es) => Eff es [Candidate]
listCandidates = do
  (_, lib) <- readLibrary
  map (viewCandidate lib) <$> listStaged

-- Apply the user's decision on one staged candidate.
--
--   Reject      the candidate is closed and the library is untouched
--   Accept      a new candidate becomes an Entry with Bullets and a link
--   MergeInto   a new candidate is pointed at an existing, unlinked Entry
--               and becomes a diff to review; nothing else changes yet
--   ApplyDiff   a linked or merging candidate overwrites exactly the named
--               fields and the link baseline moves to the incoming record
decideCandidate ::
  (ImportStore :> es, LibraryStore :> es, Clock :> es, GenUUID :> es) =>
  Id Candidate ->
  Decision ->
  Eff es (Either ServiceError Candidate)
decideCandidate candidate decision = do
  stored <- getCandidate candidate
  (_, lib) <- readLibrary
  now <- currentTime
  case (stored, registerId <$> defaultRegister lib) of
    (Nothing, _) -> pure (Left (NotFound "The candidate does not exist."))
    (_, Nothing) -> pure (Left (Upstream "The library has no default audience."))
    (Just staged, Just general)
      | stagedStatus staged /= CandidateStaged -> pure (Left (Refused ["This candidate was already decided."]))
      | otherwise -> do
          let close status = do
                markCandidate candidate status now
                pure (Right (viewCandidate lib staged) {candidateStatus = status})
              commitThen status events = do
                outcome <- commit events
                case outcome of
                  Left refusals -> pure (Left (Refused (map refusalText refusals)))
                  Right _ -> do
                    markCandidate candidate status now
                    (_, lib') <- readLibrary
                    pure (Right (viewCandidate lib' staged) {candidateStatus = status})
          case (decision, candidateMatch (viewCandidate lib staged)) of
            (Reject, _) -> close CandidateRejected
            (Accept fields tags, NewItem) -> do
              entry <- nextId
              bullets <- replicateM (length (importedBullets fields)) nextId
              commitThen CandidateAccepted (acceptEvents general entry bullets now staged fields tags)
            (MergeInto entry, NewItem)
              | Map.notMember entry (libEntries lib) -> pure (Left (NotFound "The entry to merge into does not exist."))
              | Map.member entry (libLinks lib) -> pure (Left (Refused ["That entry is already linked to a source record."]))
              | otherwise -> do
                  setMergeTarget candidate entry
                  pure (Right (viewCandidate lib staged {stagedMergeTarget = Just entry}))
            (ApplyDiff fields, LinkedItem entry _)
              | Just e <- Map.lookup entry (libEntries lib) ->
                  commitThen
                    (maybe CandidateAccepted (const CandidateMerged) (stagedMergeTarget staged))
                    (applyDiffEvents general now staged fields e)
            _ -> pure (Left (Refused ["That decision does not fit this candidate."]))
