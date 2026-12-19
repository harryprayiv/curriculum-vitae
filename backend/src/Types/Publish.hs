module Types.Publish (
  ShareToken (..),
  Snapshot (..),
  SnapshotSummary (..),
  ApplicationStatus (..),
  StatusChange (..),
  Application (..),
  NewApplication (..),
  Attachment (..),
  NotesUpdate (..),
  ApplicationCommand (..),
) where

import Data.Aeson (FromJSON, ToJSON)
import Data.Int (Int64)
import Data.OpenApi (ToSchema)
import Data.Text (Text)
import Data.Time (Day, UTCTime)
import GHC.Generics (Generic)

import Types.Compose
import Types.Core
import Types.Id (Id)

-- tokenValue is the signed string that goes in the share link. It is
-- computed from the token id and the server secret and is not stored.
data ShareToken = ShareToken
  { tokenId :: Id ShareToken
  , tokenSnapshot :: Id Snapshot
  , tokenValue :: Text
  , tokenIssuedAt :: UTCTime
  , tokenRevokedAt :: Maybe UTCTime
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- A published document with the inputs that produced it. Nothing here is
-- ever edited. The Profile and Target versions are identified by the log
-- position: replaying the log to snapshotPosition gives both as they were.
data Snapshot = Snapshot
  { snapshotId :: Id Snapshot
  , snapshotDocument :: ResolvedDocument
  , snapshotProfileName :: Text
  , snapshotTargetName :: Text
  , snapshotOverride :: RenderOverride
  , snapshotPosition :: Int64
  , snapshotPublishedAt :: UTCTime
  , snapshotTokens :: [ShareToken]
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SnapshotSummary = SnapshotSummary
  { summaryId :: Id Snapshot
  , summaryKind :: DocumentKind
  , summaryProfileName :: Text
  , summaryTargetName :: Text
  , summaryPublishedAt :: UTCTime
  , summaryTokens :: [ShareToken]
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ApplicationStatus
  = Drafted
  | Sent
  | Interviewing
  | Offer
  | Rejected
  | Withdrawn
  deriving stock (Eq, Ord, Show, Read, Enum, Bounded, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data StatusChange = StatusChange
  { changeFrom :: ApplicationStatus
  , changeTo :: ApplicationStatus
  , changeAt :: UTCTime
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data Application = Application
  { applicationId :: Id Application
  , applicationCompany :: Text
  , applicationRole :: Text
  , applicationDate :: Day
  , applicationNotes :: Maybe Text
  , applicationStatus :: ApplicationStatus
  , applicationResume :: Maybe (Id Snapshot)
  , applicationLetter :: Maybe (Id Snapshot)
  , applicationHistory :: [StatusChange]
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data NewApplication = NewApplication
  { newCompany :: Text
  , newRole :: Text
  , newDate :: Day
  , newNotes :: Maybe Text
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data Attachment = Attachment
  { attachResume :: Maybe (Id Snapshot)
  , attachLetter :: Maybe (Id Snapshot)
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

newtype NotesUpdate = NotesUpdate
  { notesText :: Maybe Text
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ApplicationCommand
  = MarkSent
  | StartInterviewing
  | ReceiveOffer
  | MarkRejected
  | Withdraw
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)
