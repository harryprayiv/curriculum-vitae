module Types.Import where

import Prelude

import Data.Maybe (Maybe)
import Data.Tuple (Tuple(..))
import Types.Core (CandidateT, DateRange, EntryKind, EntryT, Id, Namespace, RunT, TagT)
import Types.Wire (readEnum, tagOf, tagged, taggedRecord, unknownTag)
import Yoga.JSON (class ReadForeign, class WriteForeign, readImpl, writeImpl)

type ImportedFields =
  { importedTitle :: String
  , importedOrganisation :: Maybe String
  , importedLocation :: Maybe String
  , importedUrl :: Maybe String
  , importedDates :: DateRange
  , importedPriority :: Maybe Int
  , importedDescription :: String
  , importedBullets :: Array String
  }

data ImportField
  = FieldTitle
  | FieldOrganisation
  | FieldLocation
  | FieldUrl
  | FieldDates
  | FieldPriority
  | FieldDescription

derive instance Eq ImportField

importFields :: Array ImportField
importFields =
  [ FieldTitle, FieldOrganisation, FieldLocation, FieldUrl, FieldDates, FieldPriority, FieldDescription ]

importFieldName :: ImportField -> String
importFieldName = case _ of
  FieldTitle -> "FieldTitle"
  FieldOrganisation -> "FieldOrganisation"
  FieldLocation -> "FieldLocation"
  FieldUrl -> "FieldUrl"
  FieldDates -> "FieldDates"
  FieldPriority -> "FieldPriority"
  FieldDescription -> "FieldDescription"

importFieldLabel :: ImportField -> String
importFieldLabel = case _ of
  FieldTitle -> "Title"
  FieldOrganisation -> "Organisation"
  FieldLocation -> "Location"
  FieldUrl -> "URL"
  FieldDates -> "Dates"
  FieldPriority -> "Priority"
  FieldDescription -> "Description"

instance ReadForeign ImportField where
  readImpl = readEnum "ImportField" (importFields <#> \x -> Tuple (importFieldName x) x)

instance WriteForeign ImportField where
  writeImpl = writeImpl <<< importFieldName

data SourceSpec
  = GitHubSource { githubUser :: String, githubIncludeForks :: Boolean }
  | TmdbSource { tmdbPersonId :: Int }
  | ImdbFilesSource { imdbNameId :: String, imdbPrincipalsPath :: String, imdbBasicsPath :: String }
  | ImdbPasteSource { imdbPasteText :: String }

instance ReadForeign SourceSpec where
  readImpl f = tagOf f >>= case _ of
    "GitHubSource" -> GitHubSource <$> readImpl f
    "TmdbSource" -> TmdbSource <$> readImpl f
    "ImdbFilesSource" -> ImdbFilesSource <$> readImpl f
    "ImdbPasteSource" -> ImdbPasteSource <$> readImpl f
    other -> unknownTag "SourceSpec" other

instance WriteForeign SourceSpec where
  writeImpl = case _ of
    GitHubSource r -> taggedRecord "GitHubSource" r
    TmdbSource r -> taggedRecord "TmdbSource" r
    ImdbFilesSource r -> taggedRecord "ImdbFilesSource" r
    ImdbPasteSource r -> taggedRecord "ImdbPasteSource" r

type ProposedTag =
  { proposedNamespace :: Namespace
  , proposedValue :: String
  , proposedExisting :: Maybe (Id TagT)
  }

data DiffState = Unchanged | SourceChanged | UserEdited | Conflict

derive instance Eq DiffState

instance ReadForeign DiffState where
  readImpl = readEnum "DiffState"
    [ Tuple "Unchanged" Unchanged
    , Tuple "SourceChanged" SourceChanged
    , Tuple "UserEdited" UserEdited
    , Tuple "Conflict" Conflict
    ]

type FieldDiff =
  { diffField :: ImportField
  , diffSynced :: Maybe String
  , diffCurrent :: String
  , diffIncoming :: String
  , diffState :: DiffState
  }

data CandidateMatch
  = NewItem
  | LinkedItem { matchEntry :: Id EntryT, matchDiff :: Array FieldDiff }

instance ReadForeign CandidateMatch where
  readImpl f = tagOf f >>= case _ of
    "NewItem" -> pure NewItem
    "LinkedItem" -> LinkedItem <$> readImpl f
    other -> unknownTag "CandidateMatch" other

data CandidateStatus = CandidateStaged | CandidateAccepted | CandidateMerged | CandidateRejected

derive instance Eq CandidateStatus

instance ReadForeign CandidateStatus where
  readImpl = readEnum "CandidateStatus"
    [ Tuple "CandidateStaged" CandidateStaged
    , Tuple "CandidateAccepted" CandidateAccepted
    , Tuple "CandidateMerged" CandidateMerged
    , Tuple "CandidateRejected" CandidateRejected
    ]

-- An entry that may be the same thing as a new candidate. similarLinkedTo
-- names the adapter the entry is already linked to; such an entry cannot
-- take a merge.
type SimilarEntry =
  { similarEntry :: Id EntryT
  , similarTitle :: String
  , similarDates :: DateRange
  , similarLinkedTo :: Maybe String
  }

-- The import candidate as the review screen receives it.
type Candidate =
  { candidateId :: Id CandidateT
  , candidateRun :: Id RunT
  , candidateAdapter :: String
  , candidateSourceId :: String
  , candidateKind :: EntryKind
  , candidateFields :: ImportedFields
  , candidateTags :: Array ProposedTag
  , candidateStatus :: CandidateStatus
  , candidateMatch :: CandidateMatch
  , candidateSimilar :: Array SimilarEntry
  }

data Decision
  = Accept { acceptFields :: ImportedFields, acceptTags :: Array (Id TagT) }
  | MergeInto { mergeEntry :: Id EntryT }
  | ApplyDiff { applyFields :: Array ImportField }
  | Reject

instance WriteForeign Decision where
  writeImpl = case _ of
    Accept r -> taggedRecord "Accept" r
    MergeInto r -> taggedRecord "MergeInto" r
    ApplyDiff r -> taggedRecord "ApplyDiff" r
    Reject -> tagged "Reject"

type ImportRun =
  { runId :: Id RunT
  , runAdapter :: String
  , runSource :: SourceSpec
  , runStartedAt :: String
  , runFetched :: Int
  , runStaged :: Int
  }
