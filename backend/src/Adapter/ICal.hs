module Adapter.ICal (
  EventTime (..),
  CalendarEvent (..),
  CalendarDay (..),
  parseCalendar,
  workDayOf,
  unescapeText,
) where

import Data.Char (isDigit)
import Data.Maybe (isJust, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (Day, LocalTime (..), TimeOfDay, UTCTime (..), fromGregorianValid, makeTimeOfDayValid, timeOfDayToTime, utc, utcToLocalTime)
import Text.Read (readMaybe)

-- The part of RFC 5545 a work log needs: VEVENT components with their
-- UID, SUMMARY, DESCRIPTION, LOCATION, DTSTART and DTEND. Lines are
-- unfolded, TEXT values unescaped and nested components such as VALARM
-- skipped. Recurrence rules are not expanded: a recurring event is read as
-- its first occurrence.

-- A start or end as the calendar writes it. A TZID time is read as the
-- wall-clock time in that zone, which is what a call sheet means; a UTC
-- time is converted by the caller, which knows the server's zone rules.
data EventTime
  = AllDay Day
  | WallClock LocalTime
  | Universal UTCTime
  deriving stock (Eq, Show)

data CalendarEvent = CalendarEvent
  { eventUid :: Maybe Text
  , eventSummary :: Text
  , eventDescription :: Text
  , eventLocation :: Text
  , eventStart :: Maybe EventTime
  , eventEnd :: Maybe EventTime
  }
  deriving stock (Eq, Show)

-- A work day as the calendar gives it, before it is matched to a stored
-- WorkDay by UID.
data CalendarDay = CalendarDay
  { dayUid :: Text
  , dayDate :: Day
  , dayCall :: Maybe TimeOfDay
  , dayWrap :: Maybe LocalTime
  , dayProduction :: Maybe Text
  , dayLocation :: Maybe Text
  , dayTitle :: Text
  }
  deriving stock (Eq, Show)

-- Every VEVENT in the text, in file order. Text that is not a calendar
-- gives no events.
parseCalendar :: Text -> [CalendarEvent]
parseCalendar text = go (map contentLine (unfold text))
  where
    go [] = []
    go ((name, _, value) : rest)
      | name == "BEGIN" && T.toUpper value == "VEVENT" =
          let (props, after) = body (0 :: Int) [] rest
           in toEvent (reverse props) : go after
      | otherwise = go rest
    -- Collect the properties of one VEVENT, skipping nested components.
    body _ acc [] = (acc, [])
    body depth acc (l@(name, _, value) : rest)
      | name == "BEGIN" = body (depth + 1) acc rest
      | name == "END" && depth > 0 = body (depth - 1) acc rest
      | name == "END" && T.toUpper value == "VEVENT" = (acc, rest)
      | depth > 0 = body depth acc rest
      | otherwise = body depth (l : acc) rest

    toEvent props =
      let first n = listToMaybe [(params, value) | (name, params, value) <- props, name == n]
          textOf n = maybe "" (unescapeText . snd) (first n)
       in CalendarEvent
            { eventUid = fmap (T.strip . snd) (first "UID")
            , eventSummary = T.strip (textOf "SUMMARY")
            , eventDescription = textOf "DESCRIPTION"
            , eventLocation = textOf "LOCATION"
            , eventStart = first "DTSTART" >>= uncurry eventTime
            , eventEnd = first "DTEND" >>= uncurry eventTime
            }

-- Undo line folding: a line break followed by a space or a tab joins the
-- two lines.
unfold :: Text -> [Text]
unfold text = reverse (foldl step [] (T.splitOn "\n" (T.replace "\r\n" "\n" text)))
  where
    step (prev : done) line
      | Just (c, rest) <- T.uncons line, c == ' ' || c == '\t' = (prev <> rest) : done
    step done line = T.dropWhileEnd (== '\r') line : done

-- NAME;PARAM=VALUE;PARAM="QUOTED:VALUE":VALUE. The name and parameter
-- names are upper-cased; the value is kept as written.
contentLine :: Text -> (Text, [(Text, Text)], Text)
contentLine line =
  let (front, value) = splitUnquoted line
      parts = splitParams front
   in case parts of
        [] -> ("", [], value)
        (name : params) -> (T.toUpper name, map param params, value)
  where
    param p =
      let (k, v) = T.breakOn "=" p
       in (T.toUpper k, T.filter (/= '"') (T.drop 1 v))
    -- The first colon that is not inside double quotes ends the name part.
    splitUnquoted t = go' False 0 (T.unpack t)
      where
        go' _ _ [] = (t, "")
        go' quoted i (c : cs)
          | c == '"' = go' (not quoted) (i + 1) cs
          | c == ':' && not quoted = (T.take i t, T.drop (i + 1) t)
          | otherwise = go' quoted (i + 1) cs
    splitParams t = go' False [] "" (T.unpack t)
      where
        go' _ acc cur [] = reverse (T.pack (reverse cur) : acc)
        go' quoted acc cur (c : cs)
          | c == '"' = go' (not quoted) acc (c : cur) cs
          | c == ';' && not quoted = go' quoted (T.pack (reverse cur) : acc) "" cs
          | otherwise = go' quoted acc (c : cur) cs

eventTime :: [(Text, Text)] -> Text -> Maybe EventTime
eventTime params raw =
  let value = T.strip raw
      isDate = lookup "VALUE" params == Just "DATE" || T.length value == 8
   in if isDate
        then AllDay <$> dateOf value
        else do
          let (datePart, rest) = T.breakOn "T" value
          day <- dateOf datePart
          let timePart = T.drop 1 rest
              inUtc = "Z" `T.isSuffixOf` timePart
          time <- timeOf (if inUtc then T.dropEnd 1 timePart else timePart)
          pure $
            if inUtc
              then Universal (UTCTime day (timeOfDayToTime time))
              else WallClock (LocalTime day time)

dateOf :: Text -> Maybe Day
dateOf t
  | T.length t == 8, T.all isDigit t =
      do
        y <- num 0 4
        m <- num 4 2
        d <- num 6 2
        fromGregorianValid y m d
  | otherwise = Nothing
  where
    num :: (Read a) => Int -> Int -> Maybe a
    num from len = readMaybe (T.unpack (T.take len (T.drop from t)))

timeOf :: Text -> Maybe TimeOfDay
timeOf t
  | T.length t == 6, T.all isDigit t = do
      h <- num 0
      m <- num 2
      s <- num 4
      makeTimeOfDayValid h m (fromIntegral (s :: Int))
  | otherwise = Nothing
  where
    num from = readMaybe (T.unpack (T.take 2 (T.drop from t)))

-- TEXT escapes: \\ \; \, and \n or \N for a line break.
unescapeText :: Text -> Text
unescapeText = T.pack . go . T.unpack
  where
    go ('\\' : c : rest) = case c of
      'n' -> '\n' : go rest
      'N' -> '\n' : go rest
      _ -> c : go rest
    go (c : rest) = c : go rest
    go [] = []

-- The Call Time rule. An event is a work day when its title ends in "Call
-- Time", or when its description has a "Project nickname:" or "Project
-- Name:" line, which the user's call-time shortcut writes. The production
-- is that description line's value, or else the title before "Call Time".
-- A day needs a start; the wrap is the end when the end is a time after
-- the start. The caller has already turned UTC times into wall-clock
-- times, so an event still in UTC here is read by its UTC clock.
workDayOf :: CalendarEvent -> Maybe CalendarDay
workDayOf event = do
  start <- eventStart event
  let title = eventSummary event
      lowered = T.toLower title
      isCall = "call time" `T.isSuffixOf` lowered
      fromDescription =
        listToMaybe
          [ value
          | line <- T.lines (eventDescription event)
          , let (key, rest) = T.breakOn ":" line
          , T.toLower (T.strip key) `elem` ["project nickname", "project name"]
          , let value = T.strip (T.drop 1 rest)
          , not (T.null value)
          ]
      fromTitle
        | isCall = nonEmpty (T.strip (T.dropEnd (T.length "call time") title))
        | otherwise = Nothing
  if isCall || isJust fromDescription
    then
      let (date, call) = case start of
            AllDay d -> (d, Nothing)
            WallClock lt -> (localDay lt, Just (localTimeOfDay lt))
            Universal ut -> (utctDay ut, Just (localTimeOfDay (utcLocal ut)))
          wrap = case (start, eventEnd event) of
            (WallClock s, Just (WallClock e)) | e > s -> Just e
            (Universal s, Just (Universal e)) | e > s -> Just (utcLocal e)
            _ -> Nothing
       in Just
            CalendarDay
              { dayUid = maybe (syntheticUid date) id (eventUid event >>= nonEmpty)
              , dayDate = date
              , dayCall = call
              , dayWrap = wrap
              , dayProduction = case fromDescription of
                  Just p -> Just p
                  Nothing -> fromTitle
              , dayLocation = nonEmpty (oneLine (eventLocation event))
              , dayTitle = if T.null title then "Call Time" else title
              }
    else Nothing
  where
    nonEmpty t = if T.null (T.strip t) then Nothing else Just (T.strip t)
    oneLine = T.intercalate ", " . filter (not . T.null) . map T.strip . T.lines
    syntheticUid date = "no-uid:" <> T.pack (show date) <> ":" <> eventSummary event
    utcLocal = utcToLocalTime utc

