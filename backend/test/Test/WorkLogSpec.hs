module Test.WorkLogSpec (spec) where

import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (Day, LocalTime (..), TimeOfDay (..), fromGregorian)
import Data.Word (Word32)
import Test.Hspec

import Adapter.ICal (CalendarDay (..))
import Domain.Decide (decide)
import Domain.Library
import Domain.WorkMatch
import Fixture
import Service.RecordWorkDays (PlannedDay (..), calendarPlan)
import Types.Core
import Types.Events
import Types.Work

day :: Word32 -> Day -> Maybe Text -> Attribution -> WorkDay
day n date production attribution =
  WorkDay
    { workDayId = uid n
    , workDate = date
    , workCall = Just (TimeOfDay 7 0 0)
    , workWrap = Just (LocalTime date (TimeOfDay 19 0 0))
    , workProduction = production
    , workLocation = Nothing
    , workTitle = "Call Time"
    , workNote = ""
    , workCalendarUid = Just ("uid-" <> (T.pack . show) n)
    , workAttribution = attribution
    }

credit :: Word32 -> Text -> DateRange -> Entry
credit n title dates = (entry n Credit [] dates) {entryTitle = title}

years :: Int -> Int -> DateRange
years a b = Dated (yearOnly a) (Until (yearOnly b))

on :: Integer -> Int -> Int -> Day
on = fromGregorian

-- Credits as the IMDb paste imports them, and days as the calendar does.
library :: Library
library =
  build
    [ EntrySaved (credit 20 "Kevin Can F**k Himself" (years 2021 2021))
    , EntrySaved (credit 21 "Boston Strangler" (years 2023 2023))
    , EntrySaved (credit 22 "Don't Look Up" (years 2021 2021))
    , EntrySaved (credit 23 "The Gilded Age" (years 2022 2022))
    , EntrySaved (credit 24 "Ted" (years 2012 2012))
    , WorkDaySaved (day 40 (on 2021 3 1) (Just "KCFH") Unassigned)
    , WorkDaySaved (day 41 (on 2021 3 2) (Just "KCFH") Unassigned)
    , WorkDaySaved (day 42 (on 2022 1 10) (Just "Strangler") Unassigned)
    , WorkDaySaved (day 43 (on 2020 12 1) (Just "DLU") (CountsToward (uid 22)))
    , WorkDaySaved (day 44 (on 2020 12 2) (Just "dlu") Unassigned)
    , WorkDaySaved (day 45 (on 2026 4 20) (Just "Gilded Age S04") Unassigned)
    , WorkDaySaved (day 46 (on 2019 9 3) Nothing Unassigned)
    , WorkDaySaved (day 47 (on 2026 9 15) (Just "Liesure") Unassigned)
    , WorkDaySaved (day 48 (on 2026 9 16) (Just "liesure") NotWork)
    ]

group :: Text -> WorkGroup
group key = case filter ((== key) . groupKey) (workGroups library) of
  (g : _) -> g
  [] -> error ("no group " <> show key)

refused :: Library -> DomainEvent -> Bool
refused lib event = not (null (decide templates lib event))

spec :: Spec
spec = do
  describe "matching a production to a title" $ do
    it "matches every word of the production" $ do
      matchReason "Strangler" "Boston Strangler" `shouldBe` Just TitleMatches
      matchReason "Gilded Age S04" "The Gilded Age" `shouldBe` Just TitleMatches
      matchReason "Hocus Pocus 2" "Hocus Pocus 2" `shouldBe` Just TitleMatches
    it "splits a production written in camel case" $ do
      productionWords "ThePerfectCoupleS1" `shouldBe` ["the", "perfect", "couple", "s1"]
      matchReason "ThePerfectCoupleS1" "The Perfect Couple" `shouldBe` Just TitleMatches
    it "matches initials" $ do
      matchReason "KCFH" "Kevin Can F**k Himself" `shouldBe` Just InitialsMatch
      matchReason "DLU" "Don't Look Up" `shouldBe` Just InitialsMatch
    it "does not match a misspelled or different production" $ do
      matchReason "Guilded Age S03" "The Gilded Age" `shouldBe` Nothing
      matchReason "Ella" "Elementary" `shouldBe` Nothing
      matchReason "Liesure" "Ted" `shouldBe` Nothing

  describe "groups" $ do
    it "groups productions ignoring case and punctuation" $
      groupDays (group "liesure") `shouldBe` [uid 47, uid 48]
    it "labels a group with its commonest spelling, the first on a tie" $
      groupLabel (group "dlu") `shouldBe` "DLU"
    it "puts days with no production in one group" $
      groupLabel (group "") `shouldBe` "No production named"
    it "orders groups by their last day, most recent first" $
      take 2 (map groupKey (workGroups library)) `shouldBe` ["liesure", "gildedages04"]

  describe "suggestions" $ do
    it "suggests a credit whose initials match and whose year could hold the days" $
      groupSuggestions (group "kcfh") `shouldBe` [Suggestion (uid 20) InitialsMatch]
    it "allows shooting before the release year" $
      groupSuggestions (group "strangler") `shouldBe` [Suggestion (uid 21) TitleMatches]
    it "suggests the entry other days of the production count toward first" $
      groupSuggestions (group "dlu") `shouldBe` [Suggestion (uid 22) SameProduction]
    it "does not suggest a credit whose years cannot hold the days" $
      groupSuggestions (group "gildedages04") `shouldBe` []
    it "suggests nothing for days with no production" $
      groupSuggestions (group "") `shouldBe` []

  describe "commands" $ do
    it "counts distinct dates per entry" $
      daysWorked (apply (WorkDaysAttributed [uid 40, uid 41] (CountsToward (uid 20))) library)
        `shouldBe` Map.fromList [(uid 20, 2), (uid 22, 1)]
    it "refuses to count days toward an entry that does not exist" $
      refused library (WorkDaysAttributed [uid 40] (CountsToward (uid 99))) `shouldBe` True
    it "refuses a day that does not exist" $
      refused library (WorkDaysAttributed [uid 98] NotWork) `shouldBe` True
    it "refuses a wrap before the call" $
      refused library (WorkDaySaved (day 60 (on 2025 1 1) Nothing Unassigned) {workWrap = Just (LocalTime (on 2025 1 1) (TimeOfDay 6 0 0))})
        `shouldBe` True
    it "refuses a second day from the same calendar event" $
      refused library (WorkDaySaved (day 61 (on 2025 1 1) Nothing Unassigned) {workCalendarUid = Just "uid-40"}) `shouldBe` True
    it "refuses to delete an entry that work days count toward" $
      refused library (EntryDeleted (uid 22)) `shouldBe` True
    it "deletes an entry no work day counts toward" $
      refused library (EntryDeleted (uid 24)) `shouldBe` False

  describe "calendar import" $ do
    let incoming n date production =
          CalendarDay ("uid-" <> (T.pack . show) n) date (Just (TimeOfDay 7 0 0)) (Just (LocalTime date (TimeOfDay 19 0 0))) production Nothing "Call Time"
    it "keeps a day whose event did not change" $
      calendarPlan library [incoming (40 :: Int) (on 2021 3 1) (Just "KCFH")] `shouldBe` [KeepDay]
    it "updates a moved day and keeps its attribution and note" $
      case calendarPlan library [incoming (43 :: Int) (on 2020 12 5) (Just "DLU")] of
        [UpdateDay d] -> (workDate d, workAttribution d) `shouldBe` (on 2020 12 5, CountsToward (uid 22))
        other -> expectationFailure (show other)
    it "adds a day it has not seen" $
      case calendarPlan library [incoming (70 :: Int) (on 2026 1 1) Nothing] of
        [AddDay d] -> dayUid d `shouldBe` "uid-70"
        other -> expectationFailure (show other)
    it "reads only the first event with a UID" $
      length (calendarPlan library [incoming (70 :: Int) (on 2026 1 1) Nothing, incoming (70 :: Int) (on 2026 1 2) Nothing])
        `shouldBe` 1
