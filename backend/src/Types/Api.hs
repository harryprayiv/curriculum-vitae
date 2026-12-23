module Types.Api (
  LinkInfo (..),
  LibraryView (..),
  CommandResult (..),
  MissingVariants (..),
  PinRow (..),
  CoverageReport (..),
  Changed (..),
  PlaceSearch (..),
  LocationSuggestion (..),
  PageCount (..),
) where

import Data.Aeson (FromJSON, ToJSON)
import Data.Int (Int64)
import Data.OpenApi (ToSchema)
import Data.Text (Text)
import Data.Time (UTCTime)
import GHC.Generics (Generic)

import Types.Compose
import Types.Core
import Types.Id (Id)
import Types.Place (Place)
import Types.Work (DayCount)

data LinkInfo = LinkInfo
  { linkInfoEntry :: Id Entry
  , linkInfoAdapter :: Text
  , linkInfoSourceId :: Text
  , linkInfoSyncedAt :: UTCTime
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- Where the place boxes get their places (D70): nowhere, the gazetteer on
-- this machine, or a server the configuration names.
data PlaceSearch
  = SearchOff
  | SearchLocal
  | SearchRemote
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- One location written as free text, the entries that carry it and have
-- no place yet, and the places it could be (D72).
data LocationSuggestion = LocationSuggestion
  { suggestionText :: Text
  , suggestionEntries :: [Id Entry]
  , suggestionTitles :: [Text]
  , suggestionPlaces :: [Place]
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- How many pages a draft makes as a PDF in its template (D83).
newtype PageCount = PageCount
  { pageCount :: Int
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- The whole current library in one answer. The frontend holds exactly this
-- and reads it again after every accepted command.
data LibraryView = LibraryView
  { viewPosition :: Int64
  , viewIdentity :: Identity
  , viewTags :: [Tag]
  , viewRegisters :: [Register]
  , viewEntries :: [Entry]
  , viewBullets :: [Bullet]
  , viewParagraphs :: [Paragraph]
  , viewProfiles :: [Profile]
  , viewTargets :: [Target]
  , viewSelections :: [Selection]
  , viewLint :: [LintSetting]
  , viewTemplates :: [Template]
  , viewLinks :: [LinkInfo]
  , viewShareBase :: Text
  , viewRolls :: [Roll]
  , viewPeople :: [Person]
  , viewDayCounts :: [DayCount]
  , viewPlaceSearch :: PlaceSearch
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

newtype CommandResult = CommandResult
  { resultPosition :: Int64
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data MissingVariants = MissingVariants
  { missingRegister :: Id Register
  , missingItems :: [ItemRef]
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PinRow = PinRow
  { pinProfile :: Id Profile
  , pinTarget :: Id Target
  , pinItem :: ItemRef
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CoverageReport = CoverageReport
  { coverageUnusedTags :: [Id Tag]
  , coverageUntagged :: [ItemRef]
  , coverageMissingVariants :: [MissingVariants]
  , coverageNeverIncluded :: [ItemRef]
  , coverageIneffectivePins :: [PinRow]
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- What the live stream sends after each accepted batch of events.
data Changed = Changed
  { changedPosition :: Int64
  , changedTypes :: [Text]
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)
