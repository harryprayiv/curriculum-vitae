module Test.RollSpec (spec) where

import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Data.Time (LocalTime (..), TimeOfDay (..), fromGregorian)
import Data.Word (Word32)
import Test.Hspec

import Domain.Decide (decide)
import Domain.Library
import Domain.Resolve
import Fixture
import Types.Compose
import Types.Core
import Types.Events
import Types.Id (Id)
import Types.Work

named :: Word32 -> EntryKind -> Text -> [Id Tag] -> DateRange -> Entry
named n kind title tags dates = (entry n kind tags dates) {entryTitle = title}

year :: Int -> DateRange
year y = Dated (yearOnly y) (Until (yearOnly y))

worked :: Word32 -> Word32 -> Int -> DomainEvent
worked n credit d =
  let date = fromGregorian 2015 1 d
   in WorkDaySaved
        WorkDay
          { workDayId = uid n
          , workDate = date
          , workCall = Just (TimeOfDay 7 0 0)
          , workWrap = Just (LocalTime date (TimeOfDay 19 0 0))
          , workProduction = Nothing
          , workLocation = Nothing
          , workTitle = "Call Time"
          , workNote = ""
          , workCalendarUid = Nothing
          , workAttribution = CountsToward (uid credit)
          }

roll :: Word32 -> Roll
roll owner = Roll (uid owner) [Credit] (QTag tagLighting) NewestFirst 12 0 [] [] Nothing Nothing

-- A job and four credits. 21, 22 and 23 carry the lighting tag; 24 does
-- not. 22 has three work days and 21 one.
events :: [DomainEvent]
events =
  [ EntrySaved (named 20 Employment "Rigging electrician" [] (Dated (inMonth 2008 1) Present))
  , EntrySaved (named 21 Credit "Patriots Day" [tagLighting] (year 2016))
  , EntrySaved (named 22 Credit "Ted 2" [tagLighting, tagSenior] (year 2015))
  , EntrySaved (named 23 Credit "Afterfall" [tagLighting] Undated)
  , EntrySaved (named 24 Credit "Ted" [] (year 2012))
  , worked 40 22 1
  , worked 41 22 2
  , worked 42 22 3
  , worked 43 21 4
  ]

listed :: Library -> [Section] -> [[Id Entry]]
listed l sections =
  let doc = resolveWith 7 l (resumeProfile sections) (target [] general [general]) Map.empty emptyOverride Nothing
   in [map riEntry (reRoll e) | s <- rdSections doc, EntriesBody es <- [rsBody s], e <- es, not (null (reRoll e))]

warnings :: Library -> [ResolveWarning]
warnings l = rdWarnings (resolveWith 7 l (resumeProfile [jobs]) (target [] general [general]) Map.empty emptyOverride Nothing)

years :: Library -> [Text]
years l =
  let doc = resolveWith 7 l (resumeProfile [jobs]) (target [] general [general]) Map.empty emptyOverride Nothing
   in [riYears i | s <- rdSections doc, EntriesBody es <- [rsBody s], e <- es, i <- reRoll e]

jobs :: Section
jobs = section 50 [Employment] QTrue 9 9

with :: Roll -> Library
with r = build (events <> [RollSaved r])

refused :: Library -> DomainEvent -> Bool
refused l e = not (null (decide templates l e))

spec :: Spec
spec = do
  describe "listing" $ do
    it "lists matching entries newest first, undated last" $
      listed (with (roll 20)) [jobs] `shouldBe` [[uid 21, uid 22, uid 23]]
    it "orders by days worked when asked" $
      listed (with (roll 20) {rollOrder = MostDaysFirst}) [jobs] `shouldBe` [[uid 22, uid 21, uid 23]]
    it "leaves out entries below the day minimum" $
      listed (with (roll 20) {rollMinDays = 2}) [jobs] `shouldBe` [[uid 22]]
    it "keeps pins whatever the query and the minimum" $
      listed (with (roll 20) {rollMinDays = 2, rollPins = [uid 24]}) [jobs] `shouldBe` [[uid 22, uid 24]]
    it "keeps the newest when there are more than the maximum" $
      listed (with (roll 20) {rollMax = 1}) [jobs] `shouldBe` [[uid 21]]
    it "leaves out exclusions" $
      listed (with (roll 20) {rollExclusions = [uid 21]}) [jobs] `shouldBe` [[uid 22, uid 23]]
    it "does not list an entry shown in full in the document" $
      listed (with (roll 20)) [jobs, section 51 [Credit] (QTag tagSenior) 9 9] `shouldBe` [[uid 21, uid 23]]
    it "lets the first list in the document claim an entry" $ do
      let two = build (events <> [EntrySaved (named 25 Employment "Lighting technician" [] (year 2010)), RollSaved (roll 20), RollSaved (roll 25)])
      listed two [jobs] `shouldBe` [[uid 21, uid 22, uid 23]]
    it "prints the title, the years and the days" $ do
      let doc = resolveWith 7 (with (roll 20)) (resumeProfile [jobs]) (target [] general [general]) Map.empty emptyOverride Nothing
      [reRoll e | s <- rdSections doc, EntriesBody es <- [rsBody s], e <- es, reId e == uid 20]
        `shouldBe` [[RollItem (uid 21) "Patriots Day" "2016" 1, RollItem (uid 22) "Ted 2" "2015" 3, RollItem (uid 23) "Afterfall" "" 0]]
    it "warns when the pins alone exceed the maximum" $
      warnings (with (roll 20) {rollMax = 1, rollPins = [uid 23, uid 24]}) `shouldContain` [PinsExceedRollLimit (uid 20) 2 1]
    it "counts a listed entry as included in the document" $ do
      let doc = resolveWith 7 (with (roll 20)) (resumeProfile [jobs]) (target [] general [general]) Map.empty emptyOverride Nothing
      includedItems doc `shouldContain` [EntryRef (uid 23)]

  describe "years" $ do
    it "prints a span with an en dash" $
      rollYears (Dated (yearOnly 2019) (Until (yearOnly 2020))) `shouldBe` "2019\x2013\&2020"
    it "prints an open span with a trailing en dash" $
      rollYears (Dated (inMonth 2024 3) Present) `shouldBe` "2024\x2013"
    it "prints one year once" $
      rollYears (Dated (inMonth 2016 3) (Until (inMonth 2016 9))) `shouldBe` "2016"

  describe "leaving the years out" $ do
    it "prints years unless the roll says otherwise" $
      years (with (roll 20)) `shouldBe` ["2016", "2015", ""]
    it "prints titles alone when the roll leaves the years out" $
      years (with ((roll 20) {rollHideYears = Just True})) `shouldBe` ["", "", ""]
    it "reads a roll saved before the switch existed as printing years" $
      years (with ((roll 20) {rollHideYears = Nothing})) `shouldBe` years (with ((roll 20) {rollHideYears = Just False}))

  describe "commands" $ do
    let base = build events
    it "refuses a roll on an entry that does not exist" $
      refused base (RollSaved (roll 99)) `shouldBe` True
    it "refuses a roll that pins its own entry" $
      refused base (RollSaved (roll 20) {rollPins = [uid 20]}) `shouldBe` True
    it "refuses a roll that both pins and excludes an entry" $
      refused base (RollSaved (roll 20) {rollPins = [uid 21], rollExclusions = [uid 21]}) `shouldBe` True
    it "refuses a roll with no kinds or no room" $ do
      refused base (RollSaved (roll 20) {rollKinds = []}) `shouldBe` True
      refused base (RollSaved (roll 20) {rollMax = 0}) `shouldBe` True
    it "counts a roll query as a use of its tag" $
      refused (with (roll 20) {rollQuery = QTag tagNix}) (TagDeleted tagNix) `shouldBe` True
    it "carries a roll query through a tag merge" $
      fmap rollQuery (Map.lookup (uid 20) (libRolls (apply (TagMerged tagLighting tagNix) (with (roll 20)))))
        `shouldBe` Just (QTag tagNix)
    it "drops a deleted entry from other rolls' pins" $
      fmap rollPins (Map.lookup (uid 20) (libRolls (apply (EntryDeleted (uid 24)) (with (roll 20) {rollPins = [uid 24]}))))
        `shouldBe` Just []
