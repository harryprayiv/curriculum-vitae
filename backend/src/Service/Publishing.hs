module Service.Publishing (
  publish,
  listSnapshots,
  getSnapshot,
  issueToken,
  revokeToken,
  sharedSnapshot,
  sharedPdf,
) where

import Data.ByteString (ByteString)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Effectful

import DB.SnapshotRows (SnapshotRow (..), TokenRow (..))
import Domain.Library (Library (..))
import Domain.Resolve (resolve)
import Domain.Token (Secret, signToken, verifyToken)
import Effect.Clock
import Effect.GenUUID
import Effect.LibraryStore
import Effect.Pdf
import Effect.SnapshotStore
import Service.Error
import Types.Compose
import Types.Id (Id)
import Types.Publish

toToken :: Secret -> TokenRow -> ShareToken
toToken secret row =
  ShareToken
    { tokenId = tokenRowId row
    , tokenSnapshot = tokenRowSnapshot row
    , tokenValue = signToken secret (tokenRowId row) (tokenRowSnapshot row)
    , tokenIssuedAt = tokenRowIssuedAt row
    , tokenRevokedAt = tokenRowRevokedAt row
    }

toSnapshot :: Secret -> SnapshotRow -> [TokenRow] -> Snapshot
toSnapshot secret row tokens =
  Snapshot
    { snapshotId = snapshotRowId row
    , snapshotDocument = snapshotRowDocument row
    , snapshotProfileName = snapshotRowProfileName row
    , snapshotTargetName = snapshotRowTargetName row
    , snapshotOverride = snapshotRowOverride row
    , snapshotPosition = snapshotRowPosition row
    , snapshotPublishedAt = snapshotRowPublishedAt row
    , snapshotTokens = map (toToken secret) tokens
    }

-- Freeze the current resolution of a draft. The document is resolved from
-- the library as it is now, rendered to PDF, and stored with the inputs
-- that produced it and one share token. If the PDF cannot be rendered
-- nothing is stored. Lint warnings never stop a publish.
publish ::
  (LibraryStore :> es, SnapshotStore :> es, Pdf :> es, Clock :> es, GenUUID :> es) =>
  Secret ->
  Draft ->
  Eff es (Either ServiceError Snapshot)
publish secret draft = do
  (position, lib) <- readLibrary
  case resolve position lib draft of
    Left reason -> pure (Left (NotFound reason))
    Right document -> do
      rendered <- renderPdf document
      case rendered of
        Left reason -> pure (Left (Upstream reason))
        Right pdf -> do
          snapshot <- nextId
          token <- nextId
          now <- currentTime
          let row =
                SnapshotRow
                  { snapshotRowId = snapshot
                  , snapshotRowDocument = document
                  , snapshotRowProfileName = maybe "" profileName (Map.lookup (draftProfile draft) (libProfiles lib))
                  , snapshotRowTargetName = maybe "" targetName (Map.lookup (draftTarget draft) (libTargets lib))
                  , snapshotRowOverride = draftOverride draft
                  , snapshotRowPosition = position
                  , snapshotRowPublishedAt = now
                  }
              tokenRow = TokenRow token snapshot now Nothing
          saveSnapshot row pdf tokenRow
          pure (Right (toSnapshot secret row [tokenRow]))

listSnapshots :: (SnapshotStore :> es) => Secret -> Eff es [SnapshotSummary]
listSnapshots secret = do
  rows <- listSnapshotRows
  tokens <- allTokenRows
  pure
    [ SnapshotSummary
      { summaryId = snapshotRowId row
      , summaryKind = rdKind (snapshotRowDocument row)
      , summaryProfileName = snapshotRowProfileName row
      , summaryTargetName = snapshotRowTargetName row
      , summaryPublishedAt = snapshotRowPublishedAt row
      , summaryTokens = [toToken secret t | t <- tokens, tokenRowSnapshot t == snapshotRowId row]
      }
    | row <- rows
    ]

getSnapshot :: (SnapshotStore :> es) => Secret -> Id Snapshot -> Eff es (Either ServiceError Snapshot)
getSnapshot secret snapshot = do
  row <- getSnapshotRow snapshot
  case row of
    Nothing -> pure (Left (NotFound "The snapshot does not exist."))
    Just found -> Right . toSnapshot secret found <$> tokenRowsFor snapshot

issueToken ::
  (SnapshotStore :> es, Clock :> es, GenUUID :> es) =>
  Secret ->
  Id Snapshot ->
  Eff es (Either ServiceError ShareToken)
issueToken secret snapshot = do
  row <- getSnapshotRow snapshot
  case row of
    Nothing -> pure (Left (NotFound "The snapshot does not exist."))
    Just _ -> do
      token <- nextId
      now <- currentTime
      let tokenRow = TokenRow token snapshot now Nothing
      addToken tokenRow
      pure (Right (toToken secret tokenRow))

-- Revoking stops the link working. The snapshot is untouched.
revokeToken ::
  (SnapshotStore :> es, Clock :> es) =>
  Secret ->
  Id ShareToken ->
  Eff es (Either ServiceError ShareToken)
revokeToken secret token = do
  now <- currentTime
  revokeTokenAt token now
  row <- getTokenRow token
  pure (maybe (Left (NotFound "The share token does not exist.")) (Right . toToken secret) row)

-- What the share route may show for a presented token string: the snapshot
-- when the signature verifies against the token's own snapshot and the
-- token is not revoked, and nothing otherwise. A malformed string, a bad
-- signature, an unknown token and a revoked token all give the same answer.
sharedSnapshot :: (SnapshotStore :> es) => Secret -> Text -> Eff es (Maybe SnapshotRow)
sharedSnapshot secret presented =
  case verifyToken secret presented of
    Nothing -> pure Nothing
    Just (token, signedFor) -> do
      row <- getTokenRow token
      case row of
        Just found
          | signedFor (tokenRowSnapshot found)
          , Nothing <- tokenRowRevokedAt found ->
              getSnapshotRow (tokenRowSnapshot found)
        _ -> pure Nothing

sharedPdf :: (SnapshotStore :> es) => Secret -> Text -> Eff es (Maybe ByteString)
sharedPdf secret presented = do
  row <- sharedSnapshot secret presented
  case row of
    Nothing -> pure Nothing
    Just found -> getSnapshotPdf (snapshotRowId found)
