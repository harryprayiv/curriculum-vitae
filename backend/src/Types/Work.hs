module Types.Work (
  Attribution (..),
  WorkDay (..),
  SuggestReason (..),
  Suggestion (..),
  WorkGroup (..),
  WorkLogView (..),
  CalendarUpload (..),
  CalendarResult (..),
  DayCount (..),
) where

import Data.Aeson (FromJSON, ToJSON)
import Data.OpenApi (ToSchema)
import Data.Text (Text)
import Data.Time (Day, LocalTime, TimeOfDay)
import GHC.Generics (Generic)

import Types.Core (Entry)
import Types.Id (Id)

-- What a work day counts toward. A day is unassigned until the user says
-- otherwise; NotWork marks a calendar entry that was not paid work, such as
-- a personal event logged with the same shortcut.
data Attribution
  = Unassigned
  | CountsToward (Id Entry)
  | NotWork
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- One day of work, from the calendar or logged by hand.
--
--   workCall         the call time, when known
--   workWrap         the end of the day as a date and time, because a
--                    night shoot wraps on the next day; only with a call
--   workProduction   the production as the log names it, for example
--                    "KCFH" or "Gilded Age S04"
--   workTitle        the calendar event's title, or what the user typed
--   workCalendarUid  the calendar event's UID; a re-import updates the day
--                    with the same UID and keeps its note and attribution
data WorkDay = WorkDay
  { workDayId :: Id WorkDay
  , workDate :: Day
  , workCall :: Maybe TimeOfDay
  , workWrap :: Maybe LocalTime
  , workProduction :: Maybe Text
  , workLocation :: Maybe Text
  , workTitle :: Text
  , workNote :: Text
  , workCalendarUid :: Maybe Text
  , workAttribution :: Attribution
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- Why an entry is suggested for a group of days.
--
--   SameProduction  other days of this production already count toward it
--   TitleMatches    every word of the production name is a word of the
--                   entry title
--   InitialsMatch   the production name is the initials of the title,
--                   as "KCFH" for "Kevin Can F**k Himself"
data SuggestReason
  = SameProduction
  | TitleMatches
  | InitialsMatch
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data Suggestion = Suggestion
  { suggestEntry :: Id Entry
  , suggestReason :: SuggestReason
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- Days that belong together on the work log screen: the same production
-- name with case, spaces and punctuation ignored, or, for days with no
-- production, all of them in one group. groupDays is in date order.
data WorkGroup = WorkGroup
  { groupKey :: Text
  , groupLabel :: Text
  , groupDays :: [Id WorkDay]
  , groupFirst :: Day
  , groupLast :: Day
  , groupSuggestions :: [Suggestion]
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data WorkLogView = WorkLogView
  { logDays :: [WorkDay]
  , logGroups :: [WorkGroup]
  , logCalendarConfigured :: Bool
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

newtype CalendarUpload = CalendarUpload
  { calendarText :: Text
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- What a calendar import did.
--
--   resultEvents     events in the calendar
--   resultWorkDays   events that are work days by the Call Time rule
--   resultAdded      new days
--   resultUpdated    days whose calendar fields changed
--   resultUnchanged  days already up to date
data CalendarResult = CalendarResult
  { resultEvents :: Int
  , resultWorkDays :: Int
  , resultAdded :: Int
  , resultUpdated :: Int
  , resultUnchanged :: Int
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- The number of distinct dates that count toward an entry.
data DayCount = DayCount
  { countEntry :: Id Entry
  , countDays :: Int
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)
