module Types.Api (
  LinkInfo (..),
  LibraryView (..),
  CommandResult (..),
  MissingVariants (..),
  PinRow (..),
  CoverageReport (..),
  Changed (..),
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
import Types.Work (DayCount)

data LinkInfo = LinkInfo
  { linkInfoEntry :: Id Entry
  , linkInfoAdapter :: Text
  , linkInfoSourceId :: Text
  , linkInfoSyncedAt :: UTCTime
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
  , viewPlaceSearch :: Bool
  -- ^ Whether a geocoder is configured. With none, places are typed by
  -- hand.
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
