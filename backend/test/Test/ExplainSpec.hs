module Test.ExplainSpec (spec) where

import Data.Aeson (encode)
import qualified Data.List as List
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (LocalTime (..), TimeOfDay (..), fromGregorian)
import Data.Word (Word32)
import Test.Hspec

import Domain.Explain
import Domain.Library
import Fixture
import Types.Compose
import Types.Core
import Types.Events
import Types.Id (Id)
import Types.Why
import Types.Work

named :: Word32 -> EntryKind -> Text -> [Id Tag] -> DateRange -> Entry
named n kind title tags dates = (entry n kind tags dates) {entryTitle = title}

year :: Int -> DateRange
year y = Dated (yearOnly y) (Until (yearOnly y))

worked :: Word32 -> Word32 -> Int -> DomainEvent
worked n counted d =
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
          , workAttribution = CountsToward (uid counted)
          }

jobs, credits, letters :: Section
jobs = (section 50 [Employment] QTrue 9 1) {sectionHeading = "Work"}
credits = (section 51 [Credit] (QTag tagSenior) 1 9) {sectionHeading = "Selected credits"}
letters = Section (uid 52) "Opening" BindParagraphs (QTag tagHaskell) 1 0 Nothing

profile :: Profile
profile = resumeProfile [jobs, credits]

letter :: Profile
letter = Profile (uid 101) "Letter" CoverLetter "ats-plain" [letters] Nothing

aim :: Target
aim = target [(tagSenior, 5)] general [general]

-- A job with a list under it that takes lighting credits with at least one
-- work day, most days first, two at most.
--
--   21 Patriots Day   lighting, 1 day    listed
--   22 Ted 2          lighting + senior  printed in full in Selected credits
--   23 Afterfall      lighting, no days  too few days
--   24 Ted            no tags            fails the rule
--   25 Detroit        lighting, 3 days   listed
--   26 Joy            lighting, 1 day    over the limit
--   27 Spotlight      lighting, 2 days   removed from the list by hand
--   28 Black Mass     lighting, 2 days   excluded for this profile and target
--   29 A degree       education          wrong kind
events :: Roll -> [DomainEvent]
events r =
  [ EntrySaved (named 20 Employment "Rigging electrician" [] (Dated (inMonth 2008 1) Present))
  , BulletSaved (bullet 70 20 [])
  , BulletSaved (bullet 71 20 [])
  , EntrySaved (named 21 Credit "Patriots Day" [tagLighting] (year 2016))
  , EntrySaved (named 22 Credit "Ted 2" [tagLighting, tagSenior] (year 2015))
  , EntrySaved (named 23 Credit "Afterfall" [tagLighting] Undated)
  , EntrySaved (named 24 Credit "Ted" [] (year 2012))
  , EntrySaved (named 25 Credit "Detroit" [tagLighting] (year 2017))
  , EntrySaved (named 26 Credit "Joy" [tagLighting] (year 2014))
  , EntrySaved (named 27 Credit "Spotlight" [tagLighting] (year 2015))
  , EntrySaved (named 28 Credit "Black Mass" [tagLighting] (year 2015))
  , EntrySaved (named 29 Education "A degree" [] (year 2001))
  , ParagraphSaved (Paragraph (uid 80) "Hello" [tagHaskell] (inGeneral "Hello {company}") Nothing)
  , ParagraphSaved (Paragraph (uid 81) "Other hello" [tagNix] (inGeneral "Hi") Nothing)
  , worked 40 25 1
  , worked 41 25 2
  , worked 42 25 3
  , worked 43 21 4
  , worked 44 26 5
  , worked 45 27 6
  , worked 46 27 7
  , worked 47 28 8
  , worked 48 28 9
  , worked 49 22 10
  , ProfileSaved profile
  , ProfileSaved letter
  , TargetSaved aim
  , RollSaved r
  , MarkSet (profileId profile) (targetId aim) (EntryRef (uid 28)) (Just Excluded)
  ]

baseRoll :: Roll
baseRoll = Roll (uid 20) [Credit] (QTag tagLighting) MostDaysFirst 2 1 [] [uid 27] Nothing Nothing

lib :: Library
lib = build (events baseRoll)

-- Skills and references. The job carries nix, the credit carries
-- lighting. Nothing carries rigging. The target weighs welding below zero.
-- The skills section takes skill and tool tags that the document shows,
-- one at most; the references section takes two people.
rigging, welding :: Id Tag
rigging = uid 14
welding = uid 15

someone :: Word32 -> Text -> ReferenceStatus -> [Id Entry] -> Person
someone n name status linked =
  Person
    { personId = uid n
    , personName = name
    , personRelationship = "Gaffer on the show"
    , personTitle = Nothing
    , personOrganisation = Nothing
    , personEmail = Nothing
    , personPhone = Nothing
    , personNotes = ""
    , personTags = []
    , personEntries = linked
    , personReference = status
    , personShareContact = False
    }

everything, skillList, referenceList :: Section
everything = section 60 [Employment, Credit] QTrue 9 9
skillList = Section (uid 61) "Skills" (BindSkills [Skill, Tool] True) QTrue 1 0 Nothing
referenceList = Section (uid 62) "References" BindReferences QTrue 2 0 Nothing

derivedProfile :: Bool -> Profile
derivedProfile evidenced =
  Profile (uid 102) "Derived" Resume "ats-plain" [everything, skillList {sectionBinding = BindSkills [Skill, Tool] evidenced}, referenceList] Nothing

derivedTarget :: Target
derivedTarget = Target (uid 201) "Derived" [Weight welding (-2)] general [general]

derivedLib :: Bool -> Library
derivedLib evidenced =
  build
    [ TagCreated (Tag rigging Skill "rigging" Nothing)
    , TagCreated (Tag welding Skill "welding" Nothing)
    , EntrySaved (named 20 Employment "Rigging electrician" [tagNix] (Dated (inMonth 2008 1) Present))
    , EntrySaved (named 21 Credit "Ted 2" [tagLighting] (year 2015))
    , PersonSaved (someone 70 "Ana" (Agreed (fromGregorian 2026 12 1)) [uid 21])
    , PersonSaved (someone 71 "Bo" (Agreed (fromGregorian 2026 11 1)) [])
    , PersonSaved (someone 72 "Cy" NotAsked [uid 21])
    , PersonSaved (someone 73 "Dee" (Agreed (fromGregorian 2026 10 1)) [])
    , ProfileSaved (derivedProfile evidenced)
    , TargetSaved derivedTarget
    ]

derivedDraft :: Draft
derivedDraft = Draft (uid 102) (uid 201) emptyOverride Nothing

draft :: Draft
draft = Draft (profileId profile) (targetId aim) emptyOverride Nothing

underJob :: ListRef
underJob = RollList (uid 20)

traceIn :: Library -> Draft -> ListRef -> ItemRef -> Trace
traceIn l d ref item = asked l d ref (SubjectItem item)

asked :: Library -> Draft -> ListRef -> Subject -> Trace
asked l d ref subject =
  just (List.find ((== ref) . traceList) (whyTraces (right (explainItem l d subject))))

stoppedBy :: Trace -> Maybe StepKey
stoppedBy t = listToMaybe [stepKey s | s <- traceSteps t, stepResult s == StepFailed]

credit :: Word32 -> ItemRef
credit = EntryRef . uid

-- Every item through every list of a document: no trace may disagree
-- with the document.
agrees :: Library -> Draft -> Expectation
agrees l d =
  [ (subject, traceName t)
  | subject <-
      map SubjectItem (allItemRefs l)
        <> map SubjectTag (Map.keys (libTags l))
        <> map SubjectPerson (Map.keys (libPeople l))
  , t <- whyTraces (right (explainItem l d subject))
  , any ((== StepUnexplained) . stepKey) (traceSteps t)
  ]
    `shouldBe` []

spec :: Spec
spec = do
  describe "one entry in the list under a job" $ do
    let why n = traceIn lib draft underJob (credit n)
    it "says a listed entry is printed" $ do
      traceShown (why 25) `shouldBe` True
      traceShown (why 21) `shouldBe` True
      stoppedBy (why 25) `shouldBe` Nothing
    it "names the entry already printed in full elsewhere" $ do
      stoppedBy (why 22) `shouldBe` Just StepElsewhere
      traceSummary (why 22) `shouldSatisfy` T.isInfixOf "Selected credits"
    it "names too few work days" $ stoppedBy (why 23) `shouldBe` Just StepDays
    it "names the rule and marks the line that fails" $ do
      stoppedBy (why 24) `shouldBe` Just StepRule
      [ruleHolds r | s <- traceSteps (why 24), stepKey s == StepRule, r <- stepRule s] `shouldBe` [False]
    it "names the limit, with the rank and the last one listed" $ do
      stoppedBy (why 26) `shouldBe` Just StepLimit
      traceSummary (why 26) `shouldSatisfy` T.isInfixOf "ranks 3 of 3"
      traceSummary (why 26) `shouldSatisfy` T.isInfixOf "Patriots Day"
    it "names removal from the list by hand" $ stoppedBy (why 27) `shouldBe` Just StepListExcluded
    it "names exclusion for the profile and target" $ stoppedBy (why 28) `shouldBe` Just StepExcluded
    it "names the wrong kind" $ stoppedBy (why 29) `shouldBe` Just StepKind
    it "never lists the job under itself" $ stoppedBy (why 20) `shouldBe` Just StepSelf
    it "does not check the rule or the days of a pinned entry" $ do
      let pinned = build (events baseRoll {rollPins = [uid 24]})
          t = traceIn pinned draft underJob (credit 24)
      traceShown t `shouldBe` True
      [stepResult s | s <- traceSteps t, stepKey s `elem` [StepKind, StepRule, StepDays]] `shouldBe` [StepSkipped, StepSkipped, StepSkipped]
    it "says the list is not printed when its job is not" $ do
      let off = draft {draftOverride = emptyOverride {overrideDisabled = [sectionId jobs]}}
      stoppedBy (traceIn lib off underJob (credit 25)) `shouldBe` Just StepParent

  describe "sections" $ do
    it "names the limit of a section" $ do
      let senior = build (events baseRoll <> [EntrySaved (named 30 Credit "Older" [tagSenior] (year 1999))])
      stoppedBy (traceIn senior draft (SectionList (sectionId credits)) (credit 30)) `shouldBe` Just StepLimit
    it "names a section switched off in the composer" $ do
      let off = draft {draftOverride = emptyOverride {overrideDisabled = [sectionId credits]}}
      stoppedBy (traceIn lib off (SectionList (sectionId credits)) (credit 22)) `shouldBe` Just StepSwitch
    it "names a point over its entry's limit" $ do
      let point n = traceIn lib draft (SectionList (sectionId jobs)) (BulletRef (uid n))
      traceShown (point 70) `shouldBe` True
      stoppedBy (point 71) `shouldBe` Just StepLimit
    it "names the rule for a paragraph" $ do
      let para n = traceIn lib draft {draftProfile = profileId letter} (SectionList (sectionId letters)) (ParagraphRef (uid n))
      traceShown (para 80) `shouldBe` True
      stoppedBy (para 81) `shouldBe` Just StepRule

  describe "skills and references" $ do
    let l = derivedLib True
        skill t = asked l derivedDraft (SectionList (sectionId skillList)) (SubjectTag t)
        reference n = asked l derivedDraft (SectionList (sectionId referenceList)) (SubjectPerson (uid n))
    it "says which skill is printed and names the entries that show it" $ do
      traceShown (skill tagLighting) `shouldBe` True
      let why = right (explainItem l derivedDraft (SubjectTag tagLighting))
      map namedTitle (whyEvidence why) `shouldBe` ["Ted 2"]
      map namedItem (whyEvidence why) `shouldBe` [SubjectItem (EntryRef (uid 21))]
    it "names a tag of a namespace the section does not list" $ stoppedBy (skill tagHaskell) `shouldBe` Just StepKind
    it "names a weight below zero" $ stoppedBy (skill welding) `shouldBe` Just StepWeight
    it "names a skill nothing printed shows" $ stoppedBy (skill rigging) `shouldBe` Just StepEvidence
    it "does not ask for evidence when the section does not" $ do
      let open = asked (derivedLib False) derivedDraft (SectionList (sectionId skillList)) (SubjectTag rigging)
      [stepResult s | s <- traceSteps open, stepKey s == StepEvidence] `shouldBe` [StepSkipped]
      stoppedBy open `shouldBe` Just StepLimit
    it "names the limit of a skills section" $ do
      stoppedBy (skill tagNix) `shouldBe` Just StepLimit
      traceSummary (skill tagNix) `shouldSatisfy` T.isInfixOf "ranks 2 of 2"
    it "says which reference is printed and names the shared entries" $ do
      traceShown (reference 70) `shouldBe` True
      traceShown (reference 71) `shouldBe` True
      map namedTitle (whyEvidence (right (explainItem l derivedDraft (SubjectPerson (uid 70))))) `shouldBe` ["Ted 2"]
    it "names a person who has not agreed" $ stoppedBy (reference 72) `shouldBe` Just StepAgreed
    it "names the limit of a references section" $ stoppedBy (reference 73) `shouldBe` Just StepLimit
    it "shows a skills section from its own side" $ do
      let list = right (explainList l derivedDraft (SectionList (sectionId skillList)))
      map namedTitle (listWhyPrinted list) `shouldBe` ["skill:lighting"]
      [(stageKey s, map namedTitle (stageStopped s)) | s <- listWhyStages list, stageStoppedCount s > 0]
        `shouldBe` [ (StepKind, ["lang:haskell", "level:senior"])
                   , (StepWeight, ["skill:welding"])
                   , (StepEvidence, ["skill:rigging"])
                   , (StepLimit, ["tool:nix"])
                   ]
    it "agrees with the document" $ do
      agrees l derivedDraft
      agrees (derivedLib False) derivedDraft
      agrees l derivedDraft {draftOverride = emptyOverride {overrideDisabled = [sectionId skillList, sectionId referenceList]}}

  describe "agreement with the document" $ do
    it "holds for every item and list of the fixture" $ do
      agrees lib draft
      agrees lib draft {draftProfile = profileId letter}
    it "holds with sections switched off and reordered" $ do
      agrees lib draft {draftOverride = RenderOverride [sectionId credits, sectionId jobs] []}
      agrees lib draft {draftOverride = emptyOverride {overrideDisabled = [sectionId credits]}}
      agrees lib draft {draftOverride = emptyOverride {overrideDisabled = [sectionId jobs]}}
    it "holds across list settings" $
      mapM_
        (\r -> agrees (build (events r)) draft)
        [ baseRoll {rollMax = 1}
        , baseRoll {rollMax = 9, rollMinDays = 0}
        , baseRoll {rollOrder = NewestFirst, rollMax = 1}
        , baseRoll {rollPins = [uid 24, uid 23, uid 26], rollMax = 2}
        , baseRoll {rollPins = [uid 22], rollExclusions = []}
        , baseRoll {rollKinds = [Credit, Education], rollQuery = QTrue, rollMinDays = 0, rollMax = 3}
        , baseRoll {rollQuery = QOr [QTag tagSenior, QNot (QNamespace Skill)], rollMinDays = 0}
        ]
    it "holds with a second list that comes later in the document" $ do
      let two =
            build
              ( events baseRoll
                  <> [ EntrySaved (named 31 Employment "Best boy" [] (Dated (inMonth 2001 1) (Until (inMonth 2007 1))))
                     , RollSaved (Roll (uid 31) [Credit] QTrue NewestFirst 9 0 [] [] Nothing Nothing)
                     ]
              )
      agrees two draft
      stoppedBy (traceIn two draft (RollList (uid 31)) (credit 25)) `shouldBe` Just StepElsewhere
      traceSummary (traceIn two draft (RollList (uid 31)) (credit 25)) `shouldSatisfy` T.isInfixOf "Rigging electrician"

  describe "one list from its own side" $ do
    let list = right (explainList lib draft underJob)
        stages = listWhyStages list
    it "starts with every entry and loses the stopped ones stage by stage" $ do
      stageReached (head stages) `shouldBe` 10
      map stageKey stages `shouldBe` [StepParent, StepSelf, StepKind, StepListExcluded, StepExcluded, StepRule, StepDays, StepElsewhere, StepLimit]
      and (zipWith (\a b -> stagePassed a == stageReached b) stages (drop 1 stages)) `shouldBe` True
      all (\s -> stageReached s - stagePassed s == stageStoppedCount s) stages `shouldBe` True
    it "ends with what the document prints" $ do
      stagePassed (last stages) `shouldBe` length (listWhyPrinted list)
      map namedTitle (listWhyPrinted list) `shouldBe` ["Detroit", "Patriots Day"]
    it "puts each stopped entry in the stage that stopped it" $
      [(stageKey s, map namedTitle (stageStopped s)) | s <- stages, stageStoppedCount s > 0]
        `shouldBe` [ (StepSelf, ["Rigging electrician"])
                   , (StepKind, ["A degree"])
                   , (StepListExcluded, ["Spotlight"])
                   , (StepExcluded, ["Black Mass"])
                   , (StepRule, ["Ted"])
                   , (StepDays, ["Afterfall"])
                   , (StepElsewhere, ["Ted 2"])
                   , (StepLimit, ["Joy"])
                   ]

  describe "the lists of a document" $ do
    it "gives each section, then the lists under what it prints" $
      [(listRef l, listPrinted l) | l <- right (explainLists lib draft)]
        `shouldBe` [ (SectionList (sectionId jobs), 1)
                   , (underJob, 2)
                   , (SectionList (sectionId credits), 1)
                   ]
    it "refuses a draft whose profile does not exist" $
      explainLists lib draft {draftProfile = uid 999} `shouldBe` Left "The profile does not exist."

  describe "wire" $
    it "writes a list reference and a step key as the frontend reads them" $ do
      encode (StepRule, StepSkipped) `shouldBe` "[\"StepRule\",\"StepSkipped\"]"
      encode (RollList (uid 1)) `shouldBe` "{\"contents\":\"00000000-0000-0000-0000-000000000001\",\"tag\":\"RollList\"}"
