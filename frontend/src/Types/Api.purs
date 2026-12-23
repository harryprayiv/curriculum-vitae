module Types.Api where

import Types.Compose (LintSetting, Profile, Roll, Selection, Target, Template)
import Types.Core
import Types.Place (Place, PlaceSearchKind)
import Types.Work (DayCount)

type LinkInfo =
  { linkInfoEntry :: Id EntryT
  , linkInfoAdapter :: String
  , linkInfoSourceId :: String
  , linkInfoSyncedAt :: String
  }

-- One location written as free text, the entries that carry it and have
-- no place yet, and the places it could be.
type LocationSuggestion =
  { suggestionText :: String
  , suggestionEntries :: Array (Id EntryT)
  , suggestionTitles :: Array String
  , suggestionPlaces :: Array Place
  }

-- How many pages a draft makes as a PDF in its template.
type PageCount = { pageCount :: Int }

-- The whole current library. The frontend holds exactly what the backend
-- last sent and reads it again after every accepted command.
type LibraryView =
  { viewPosition :: Int
  , viewIdentity :: Identity
  , viewTags :: Array Tag
  , viewRegisters :: Array Register
  , viewEntries :: Array Entry
  , viewBullets :: Array Bullet
  , viewParagraphs :: Array Paragraph
  , viewProfiles :: Array Profile
  , viewTargets :: Array Target
  , viewSelections :: Array Selection
  , viewLint :: Array LintSetting
  , viewTemplates :: Array Template
  , viewLinks :: Array LinkInfo
  , viewShareBase :: String
  , viewRolls :: Array Roll
  , viewPeople :: Array Person
  , viewDayCounts :: Array DayCount
  , viewPlaceSearch :: PlaceSearchKind
  }

type CommandResult = { resultPosition :: Int }

type MissingVariants = { missingRegister :: Id RegisterT, missingItems :: Array ItemRef }

type PinRow = { pinProfile :: Id ProfileT, pinTarget :: Id TargetT, pinItem :: ItemRef }

type CoverageReport =
  { coverageUnusedTags :: Array (Id TagT)
  , coverageUntagged :: Array ItemRef
  , coverageMissingVariants :: Array MissingVariants
  , coverageNeverIncluded :: Array ItemRef
  , coverageIneffectivePins :: Array PinRow
  }
