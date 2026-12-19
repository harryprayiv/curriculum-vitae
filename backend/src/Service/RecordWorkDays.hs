module Service.RecordWorkDays (
  workLog,
  importCalendar,
  syncCalendar,
  calendarPlan,
  PlannedDay (..),
) where

import qualified Data.List as List
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Time (utcToLocalTime)
import Effectful

import Adapter.ICal
import Domain.Decide (refusalText)
import Domain.Library (Library (..))
import Domain.WorkMatch (workGroups)
import Effect.Clock
import Effect.GenUUID
import Effect.LibraryStore
import Effect.SourceFetch
import Service.Error
import Types.Events (DomainEvent (..))
import Types.Id (Id)
import Types.Work

workLog :: (LibraryStore :> es, SourceFetch :> es) => Eff es WorkLogView
workLog = do
  (_, lib) <- readLibrary
  configured <- calendarConfigured
  pure
    WorkLogView
      { logDays = List.sortOn (\d -> (workDate d, workCall d, workDayId d)) (Map.elems (libWorkDays lib))
      , logGroups = workGroups lib
      , logCalendarConfigured = configured
      }

-- Fetch the calendar from its configured link and import it.
syncCalendar ::
  (LibraryStore :> es, SourceFetch :> es, Clock :> es, GenUUID :> es) =>
  Eff es (Either ServiceError CalendarResult)
syncCalendar =
  fetchCalendar >>= \case
    Left reason -> pure (Left (Upstream reason))
    Right text -> importCalendar text

-- What a calendar import does to one work day.
data PlannedDay
  = AddDay CalendarDay
  | UpdateDay WorkDay
  | KeepDay
  deriving stock (Eq, Show)

-- Match the calendar's work days to stored days by UID (D46). A stored day
-- with the same UID takes the calendar's date, times, production, location
-- and title and keeps its note and attribution. Only the first event with
-- a given UID counts. A stored day whose event is no longer in the
-- calendar is left as it is.
calendarPlan :: Library -> [CalendarDay] -> [PlannedDay]
calendarPlan lib days = map plan (List.nubBy (\a b -> dayUid a == dayUid b) days)
  where
    byUid = Map.fromList [(uid, d) | d <- Map.elems (libWorkDays lib), Just uid <- [workCalendarUid d]]
    plan day = case Map.lookup (dayUid day) byUid of
      Nothing -> AddDay day
      Just stored ->
        let updated =
              stored
                { workDate = dayDate day
                , workCall = dayCall day
                , workWrap = dayWrap day
                , workProduction = dayProduction day
                , workLocation = dayLocation day
                , workTitle = dayTitle day
                }
         in if updated == stored then KeepDay else UpdateDay updated

-- Read a calendar file and bring the work log up to date with it. Nothing
-- outside the work log changes.
importCalendar ::
  (LibraryStore :> es, Clock :> es, GenUUID :> es) =>
  Text ->
  Eff es (Either ServiceError CalendarResult)
importCalendar text = do
  let events = parseCalendar text
  if null events
    then pure (Left (Refused ["The file holds no calendar events. Download the calendar as an .ics file and try again."]))
    else do
      localised <- mapM localise events
      (_, lib) <- readLibrary
      let plans = calendarPlan lib (mapMaybe workDayOf localised)
      saved <- fmap concat . mapM toEvent $ plans
      let result =
            CalendarResult
              { resultEvents = length events
              , resultWorkDays = length plans
              , resultAdded = length [() | AddDay _ <- plans]
              , resultUpdated = length [() | UpdateDay _ <- plans]
              , resultUnchanged = length [() | KeepDay <- plans]
              }
      if null saved
        then pure (Right result)
        else
          commit saved >>= \case
            Left refusals -> pure (Left (Refused (map refusalText refusals)))
            Right _ -> pure (Right result)
  where
    toEvent = \case
      KeepDay -> pure []
      UpdateDay d -> pure [WorkDaySaved d]
      AddDay day -> do
        new <- nextId
        pure [WorkDaySaved (fromCalendar new day)]

    -- A UTC time becomes the server's wall-clock time at that instant.
    localise event = do
      start <- traverse wallClock (eventStart event)
      end <- traverse wallClock (eventEnd event)
      pure event {eventStart = start, eventEnd = end}
    wallClock = \case
      Universal t -> do
        zone <- zoneAt t
        pure (WallClock (utcToLocalTime zone t))
      other -> pure other

fromCalendar :: Id WorkDay -> CalendarDay -> WorkDay
fromCalendar new day =
  WorkDay
    { workDayId = new
    , workDate = dayDate day
    , workCall = dayCall day
    , workWrap = dayWrap day
    , workProduction = dayProduction day
    , workLocation = dayLocation day
    , workTitle = dayTitle day
    , workNote = ""
    , workCalendarUid = Just (dayUid day)
    , workAttribution = Unassigned
    }
