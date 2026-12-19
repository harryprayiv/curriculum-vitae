module Types.Work where

import Prelude

import Data.Maybe (Maybe)
import Data.Tuple (Tuple(..))
import Types.Core (EntryT, Id, WorkDayT)
import Types.Wire (contents, readEnum, tagOf, tagged, taggedWith, unknownTag)
import Yoga.JSON (class ReadForeign, class WriteForeign, writeImpl)

-- The mirror of the backend's Types.Work. Dates and times are the text the
-- backend's Day, TimeOfDay and LocalTime use: "2026-05-05", "07:00:00" and
-- "2026-05-05T19:00:00".

data Attribution
  = Unassigned
  | CountsToward (Id EntryT)
  | NotWork

derive instance Eq Attribution

instance ReadForeign Attribution where
  readImpl f = tagOf f >>= case _ of
    "Unassigned" -> pure Unassigned
    "CountsToward" -> CountsToward <$> contents f
    "NotWork" -> pure NotWork
    other -> unknownTag "Attribution" other

instance WriteForeign Attribution where
  writeImpl = case _ of
    Unassigned -> tagged "Unassigned"
    CountsToward e -> taggedWith "CountsToward" e
    NotWork -> tagged "NotWork"

type WorkDay =
  { workDayId :: Id WorkDayT
  , workDate :: String
  , workCall :: Maybe String
  , workWrap :: Maybe String
  , workProduction :: Maybe String
  , workLocation :: Maybe String
  , workTitle :: String
  , workNote :: String
  , workCalendarUid :: Maybe String
  , workAttribution :: Attribution
  }

data SuggestReason = SameProduction | TitleMatches | InitialsMatch

derive instance Eq SuggestReason

instance ReadForeign SuggestReason where
  readImpl = readEnum "SuggestReason"
    [ Tuple "SameProduction" SameProduction, Tuple "TitleMatches" TitleMatches, Tuple "InitialsMatch" InitialsMatch ]

instance WriteForeign SuggestReason where
  writeImpl = case _ of
    SameProduction -> writeImpl "SameProduction"
    TitleMatches -> writeImpl "TitleMatches"
    InitialsMatch -> writeImpl "InitialsMatch"

type Suggestion = { suggestEntry :: Id EntryT, suggestReason :: SuggestReason }

type WorkGroup =
  { groupKey :: String
  , groupLabel :: String
  , groupDays :: Array (Id WorkDayT)
  , groupFirst :: String
  , groupLast :: String
  , groupSuggestions :: Array Suggestion
  }

type WorkLogView =
  { logDays :: Array WorkDay
  , logGroups :: Array WorkGroup
  , logCalendarConfigured :: Boolean
  }

type CalendarUpload = { calendarText :: String }

type CalendarResult =
  { resultEvents :: Int
  , resultWorkDays :: Int
  , resultAdded :: Int
  , resultUpdated :: Int
  , resultUnchanged :: Int
  }

type DayCount = { countEntry :: Id EntryT, countDays :: Int }
