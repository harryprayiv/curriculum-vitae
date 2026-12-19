module Test.ICalSpec (spec) where

import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (LocalTime (..), TimeOfDay (..), UTCTime (..), fromGregorian)
import Test.Hspec

import Adapter.ICal

-- Events in the shapes the user's call-time shortcut writes, with made-up
-- places. Lines end in CRLF and long lines are folded, as iCloud writes
-- them.
calendar :: Text
calendar =
  T.intercalate
    "\r\n"
    [ "BEGIN:VCALENDAR"
    , "VERSION:2.0"
    , "BEGIN:VEVENT"
    , "DESCRIPTION:Project nickname: WidowsBay\\nCall Location: 1 Wharf Rd\\nRock"
    , " port MA 01966\\nCall Time: Jun 5\\, 2025 at 11:00 AM"
    , "DTSTART;TZID=America/New_York:20250605T110000"
    , "DTEND;TZID=America/New_York:20250605T223000"
    , "LOCATION:1 Wharf Rd\\nRockport MA 01966"
    , "SUMMARY:WidowsBay Call Time"
    , "UID:A-1"
    , "BEGIN:VALARM"
    , "ACTION:DISPLAY"
    , "DESCRIPTION:Event reminder"
    , "END:VALARM"
    , "END:VEVENT"
    , "BEGIN:VEVENT"
    , "DTSTART;TZID=America/New_York:20200129T060000"
    , "DTEND;TZID=America/New_York:20200129T180000"
    , "LOCATION:425 Medford st.\\nCharlestown MA"
    , "SUMMARY:Call Time"
    , "UID:A-2"
    , "END:VEVENT"
    , "BEGIN:VEVENT"
    , "DESCRIPTION:Project nickname: Liesure\\nCall Location: 11 Rink Rd"
    , "DTSTART;TZID=America/New_York:20260915T083000"
    , "DTEND;TZID=America/New_York:20260915T100000"
    , "SUMMARY:Skate Time"
    , "UID:A-3"
    , "END:VEVENT"
    , "BEGIN:VEVENT"
    , "DTSTART;TZID=America/New_York:20240614T180000"
    , "DTEND;TZID=America/New_York:20240615T060000"
    , "SUMMARY:KCFH Call Time"
    , "UID:A-4"
    , "END:VEVENT"
    , "BEGIN:VEVENT"
    , "DTSTART;VALUE=DATE:20260613"
    , "DTEND;VALUE=DATE:20260614"
    , "DESCRIPTION:Project nickname: Gilded Age S04"
    , "SUMMARY:Gilded Age S04 Travel Day"
    , "UID:A-5"
    , "END:VEVENT"
    , "BEGIN:VEVENT"
    , "DTSTART;TZID=US/Eastern:20110502T060000"
    , "DTEND;TZID=US/Eastern:20110502T180000"
    , "SUMMARY:Ted Rigging Electrics"
    , "UID:A-6"
    , "END:VEVENT"
    , "BEGIN:VEVENT"
    , "DTSTART:20250101T150000Z"
    , "DTEND:20250101T230000Z"
    , "SUMMARY:Remain Call Time"
    , "UID:A-7"
    , "END:VEVENT"
    , "END:VCALENDAR"
    ]

events :: [CalendarEvent]
events = parseCalendar calendar

days :: [CalendarDay]
days = mapMaybe workDayOf events

dayFor :: Text -> CalendarDay
dayFor uid = case filter ((== uid) . dayUid) days of
  (d : _) -> d
  [] -> error ("no day " <> T.unpack uid)

spec :: Spec
spec = do
  describe "parsing" $ do
    it "reads every event and skips nested alarms" $ do
      length events `shouldBe` 7
      map eventSummary (take 1 events) `shouldBe` ["WidowsBay Call Time"]
    it "unfolds long lines and unescapes text" $
      eventDescription (head events)
        `shouldBe` "Project nickname: WidowsBay\nCall Location: 1 Wharf Rd\nRockport MA 01966\nCall Time: Jun 5, 2025 at 11:00 AM"
    it "reads zone, date-only and UTC times" $ do
      eventStart (head events) `shouldBe` Just (WallClock (LocalTime (fromGregorian 2025 6 5) (TimeOfDay 11 0 0)))
      eventStart (events !! 4) `shouldBe` Just (AllDay (fromGregorian 2026 6 13))
      eventStart (events !! 6) `shouldBe` Just (Universal (UTCTime (fromGregorian 2025 1 1) (15 * 3600)))
    it "gives no events for text that is not a calendar" $
      parseCalendar "hello" `shouldBe` []

  describe "the Call Time rule" $ do
    it "takes the production from the nickname line" $
      dayProduction (dayFor "A-1") `shouldBe` Just "WidowsBay"
    it "takes the production from the title when there is no nickname line" $
      dayProduction (dayFor "A-4") `shouldBe` Just "KCFH"
    it "keeps a bare Call Time with no production" $
      dayProduction (dayFor "A-2") `shouldBe` Nothing
    it "counts an event with a nickname line whatever its title" $
      dayProduction (dayFor "A-3") `shouldBe` Just "Liesure"
    it "ignores events with neither" $
      map dayUid days `shouldBe` ["A-1", "A-2", "A-3", "A-4", "A-5", "A-7"]
    it "reads the call and the wrap, across midnight" $ do
      let d = dayFor "A-4"
      dayDate d `shouldBe` fromGregorian 2024 6 14
      dayCall d `shouldBe` Just (TimeOfDay 18 0 0)
      dayWrap d `shouldBe` Just (LocalTime (fromGregorian 2024 6 15) (TimeOfDay 6 0 0))
    it "gives an all-day event a date and no times" $ do
      let d = dayFor "A-5"
      (dayDate d, dayCall d, dayWrap d) `shouldBe` (fromGregorian 2026 6 13, Nothing, Nothing)
    it "writes the location on one line" $
      dayLocation (dayFor "A-1") `shouldBe` Just "1 Wharf Rd, Rockport MA 01966"
    it "keeps the event title" $
      dayTitle (dayFor "A-5") `shouldBe` "Gilded Age S04 Travel Day"
