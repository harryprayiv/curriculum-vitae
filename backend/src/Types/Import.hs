module Types.Import (
  ImportedFields (..),
  ImportField (..),
  SourceLink (..),
  SourceSpec (..),
  sourceAdapter,
  RawRecord (..),
  ProposedTag (..),
  DiffState (..),
  FieldDiff (..),
  CandidateMatch (..),
  CandidateStatus (..),
  SimilarEntry (..),
  StagedCandidate (..),
  Candidate (..),
  Decision (..),
  ImportRun (..),
) where

import Data.Aeson (FromJSON, ToJSON, Value)
import Data.OpenApi (ToSchema)
import Data.Text (Text)
import Data.Time (UTCTime)
import GHC.Generics (Generic)

import Types.Core
import Types.Id (Id)
import Types.Json (RawJson)

-- The fields an adapter fills in. importedDescription is the text of the
-- default register. importedBullets are default register texts.
data ImportedFields = ImportedFields
  { importedTitle :: Text
  , importedOrganisation :: Maybe Text
  , importedLocation :: Maybe Text
  , importedUrl :: Maybe Text
  , importedDates :: DateRange
  , importedPriority :: Maybe Int
  , importedDescription :: Text
  , importedBullets :: [Text]
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- The entry level fields a re-import compares. Bullets are created on the
-- first accept and are not compared afterwards.
data ImportField
  = FieldTitle
  | FieldOrganisation
  | FieldLocation
  | FieldUrl
  | FieldDates
  | FieldPriority
  | FieldDescription
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- The link from an Entry to the source record it came from. linkSynced is
-- what the adapter produced at the last sync; it is the baseline that tells
-- a source change from a user edit.
data SourceLink = SourceLink
  { linkEntry :: Id Entry
  , linkAdapter :: Text
  , linkSourceId :: Text
  , linkSynced :: ImportedFields
  , linkRaw :: RawJson
  , linkSyncedAt :: UTCTime
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SourceSpec
  = GitHubSource {githubUser :: Text, githubIncludeForks :: Bool}
  | TmdbSource {tmdbPersonId :: Int}
  | ImdbFilesSource {imdbNameId :: Text, imdbPrincipalsPath :: Text, imdbBasicsPath :: Text}
  | ImdbPasteSource {imdbPasteText :: Text}
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

sourceAdapter :: SourceSpec -> Text
sourceAdapter = \case
  GitHubSource {} -> "github"
  TmdbSource {} -> "tmdb"
  ImdbFilesSource {} -> "imdb"
  ImdbPasteSource {} -> "imdb-paste"

-- One record as an adapter mapped it, before staging.
data RawRecord = RawRecord
  { rawSourceId :: Text
  , rawKind :: EntryKind
  , rawFields :: ImportedFields
  , rawTags :: [(Namespace, Text)]
  , rawJson :: Value
  }
  deriving stock (Eq, Show)

-- A tag an adapter suggests. proposedExisting is the Tag record with that
-- namespace and value when there is one. A candidate never creates tags.
data ProposedTag = ProposedTag
  { proposedNamespace :: Namespace
  , proposedValue :: Text
  , proposedExisting :: Maybe (Id Tag)
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DiffState
  = Unchanged
  | SourceChanged
  | UserEdited
  | Conflict
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FieldDiff = FieldDiff
  { diffField :: ImportField
  , diffSynced :: Maybe Text
  , diffCurrent :: Text
  , diffIncoming :: Text
  , diffState :: DiffState
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CandidateMatch
  = NewItem
  | LinkedItem {matchEntry :: Id Entry, matchDiff :: [FieldDiff]}
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CandidateStatus
  = CandidateStaged
  | CandidateAccepted
  | CandidateMerged
  | CandidateRejected
  deriving stock (Eq, Ord, Show, Read, Enum, Bounded, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- An Entry that may be the same thing as a new candidate: same kind, the
-- same title once case, spaces and punctuation are ignored, and dates that
-- overlap or are missing on either side. similarLinkedTo names the adapter
-- the Entry is already linked to; such an Entry cannot take a merge (D25).
data SimilarEntry = SimilarEntry
  { similarEntry :: Id Entry
  , similarTitle :: Text
  , similarDates :: DateRange
  , similarLinkedTo :: Maybe Text
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- The stored row. stagedMergeTarget is set when the user chose to merge the
-- candidate into an existing entry and has not yet reviewed the diff.
data StagedCandidate = StagedCandidate
  { stagedId :: Id Candidate
  , stagedRun :: Id ImportRun
  , stagedAdapter :: Text
  , stagedSourceId :: Text
  , stagedKind :: EntryKind
  , stagedFields :: ImportedFields
  , stagedTags :: [(Namespace, Text)]
  , stagedRaw :: Value
  , stagedStatus :: CandidateStatus
  , stagedMergeTarget :: Maybe (Id Entry)
  }
  deriving stock (Eq, Show)

-- The import candidate as the review screen sees it: the stored row plus
-- what the current library says about it. candidateSimilar is filled only
-- for a candidate that is not linked to an Entry.
data Candidate = Candidate
  { candidateId :: Id Candidate
  , candidateRun :: Id ImportRun
  , candidateAdapter :: Text
  , candidateSourceId :: Text
  , candidateKind :: EntryKind
  , candidateFields :: ImportedFields
  , candidateTags :: [ProposedTag]
  , candidateStatus :: CandidateStatus
  , candidateMatch :: CandidateMatch
  , candidateSimilar :: [SimilarEntry]
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- Accept creates a new Entry from the fields as sent, which may be the
-- adapter's or the user's edit of them. MergeInto points the candidate at an
-- existing Entry and turns it into a diff to review. ApplyDiff overwrites
-- exactly the listed fields with the incoming values and records the link.
data Decision
  = Accept {acceptFields :: ImportedFields, acceptTags :: [Id Tag]}
  | MergeInto {mergeEntry :: Id Entry}
  | ApplyDiff {applyFields :: [ImportField]}
  | Reject
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ImportRun = ImportRun
  { runId :: Id ImportRun
  , runAdapter :: Text
  , runSource :: SourceSpec
  , runStartedAt :: UTCTime
  , runFetched :: Int
  , runStaged :: Int
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)
