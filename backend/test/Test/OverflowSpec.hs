module Test.OverflowSpec (spec) where

import Data.Aeson (decode, encode)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word32)
import Test.Hspec

import Domain.Decide (decide)
import Domain.Library (Library (..), applyAll)
import Domain.Resolve
import Fixture
import Render.Markdown (markdown)
import Render.Outline
import Render.PlainText (plainText)
import Types.Compose
import Types.Core
import Types.Events
import Types.Id (Id)
import Types.Place

credit :: Word32 -> Int -> Entry
credit n y = (entry n Credit [tagLighting] (Dated (yearOnly y) (Until (yearOnly y)))) {entryTitle = "Film " <> T.pack (show y)}

-- A job and six credits, 2011 to 2016.
library :: Maybe Overflow -> Int -> Library
library overflow limit =
  build
    ( EntrySaved ((entry 20 Employment [] (Dated (inMonth 2008 1) Present)) {entryTitle = "Rigging electrician"})
        : [EntrySaved (credit (30 + fromIntegral i) (2010 + i)) | i <- [1 .. 6]]
          <> [RollSaved (Roll (uid 20) [Credit] QTrue NewestFirst limit 0 [] [] overflow Nothing)]
    )

document :: Library -> [Section] -> ResolvedDocument
document l sections = resolveWith 7 l (resumeProfile sections) (target [] general [general]) Map.empty emptyOverride Nothing

jobs :: Section
jobs = section 50 [Employment] QTrue 9 9

rollMore :: ResolvedDocument -> [Maybe Text]
rollMore doc = [reRollMore e | s <- rdSections doc, EntriesBody es <- [rsBody s], e <- es, reId e == uid 20]

more :: Text -> Maybe Overflow
more = Just . Overflow

refused :: DomainEvent -> Bool
refused e = not (null (decide templates (library Nothing 3) e))

spec :: Spec
spec = do
  describe "a roll" $ do
    it "says how many entries it left out, in the words given" $ do
      rollMore (document (library (more "more") 2) [jobs]) `shouldBe` [Just "and 4 more"]
      rollMore (document (library (more " more credits ") 2) [jobs]) `shouldBe` [Just "and 4 more credits"]
    it "says nothing when it has no overflow setting, as before" $
      rollMore (document (library Nothing 2) [jobs]) `shouldBe` [Nothing]
    it "says nothing when it left nothing out" $
      rollMore (document (library (more "more") 6) [jobs]) `shouldBe` [Nothing]
    it "does not count entries the document shows in full or the roll excludes" $ do
      let shown = section 51 [Credit] QTrue 1 9
      -- One credit is shown in full, so five are candidates and two are listed.
      rollMore (document (library (more "more") 2) [jobs, shown]) `shouldBe` [Just "and 3 more"]
      let l = build [EntrySaved ((entry 20 Employment [] Undated) {entryTitle = "Job"}), EntrySaved (credit 31 2011), EntrySaved (credit 32 2012), EntrySaved (credit 33 2013), RollSaved (Roll (uid 20) [Credit] QTrue NewestFirst 1 0 [] [uid 31] (more "more") Nothing)]
      rollMore (document l [jobs]) `shouldBe` [Just "and 1 more"]
    it "does not count pinned entries, which are always listed" $ do
      let l = build [EntrySaved ((entry 20 Employment [] Undated) {entryTitle = "Job"}), EntrySaved (credit 31 2011), EntrySaved (credit 32 2012), EntrySaved (credit 33 2013), RollSaved (Roll (uid 20) [Credit] QTrue NewestFirst 2 0 [uid 31] [] (more "more") Nothing)]
      rollMore (document l [jobs]) `shouldBe` [Just "and 1 more"]
    it "prints the count after the last listed entry in every text format" $ do
      let shape = outline (document (library (more "more") 2) [jobs])
      plainText shape `shouldSatisfy` T.isInfixOf "Film 2016 (2016), Film 2015 (2015), and 4 more"
      markdown shape `shouldSatisfy` T.isInfixOf "and 4 more"

  describe "a section" $ do
    let credits overflow = (section 51 [Credit] QTrue 2 9) {sectionOverflow = overflow}
        sectionMore doc = [rsMore s | s <- rdSections doc, rsId s == uid 51]
    it "says how many entries it left out" $
      sectionMore (document (library Nothing 3) [credits (more "more credits")]) `shouldBe` [Just "and 4 more credits"]
    it "says nothing with no overflow setting or nothing left out" $ do
      sectionMore (document (library Nothing 3) [credits Nothing]) `shouldBe` [Nothing]
      sectionMore (document (library Nothing 3) [(credits (more "more")) {sectionMaxEntries = 6}]) `shouldBe` [Nothing]
    it "does not count excluded entries" $ do
      let doc = resolveWith 7 (library Nothing 3) (resumeProfile [credits (more "more")]) (target [] general [general]) (Map.fromList [(EntryRef (uid 31), Excluded)]) emptyOverride Nothing
      sectionMore doc `shouldBe` [Just "and 3 more"]
    it "counts left-out skills in a skills section" $ do
      let skills = Section (uid 52) "Skills" (BindSkills [Skill] False) QTrue 1 0 (more "more")
          doc = document (applyAll [TagCreated (Tag (uid 70) Skill "rigging" Nothing)] (library Nothing 3)) [jobs, skills]
      [rsMore s | s <- rdSections doc, rsId s == uid 52] `shouldBe` [Just "and 1 more"]
    it "prints the line under the section in the text formats" $
      plainText (outline (document (library Nothing 3) [credits (more "more credits")])) `shouldSatisfy` T.isInfixOf "\n\nand 4 more credits\n"

  describe "commands" $ do
    it "refuse empty or very long words after the count" $ do
      refused (RollSaved (Roll (uid 20) [Credit] QTrue NewestFirst 2 0 [] [] (more "  ") Nothing)) `shouldBe` True
      refused (ProfileSaved (resumeProfile [(section 51 [Credit] QTrue 2 9) {sectionOverflow = more (T.replicate 41 "x")}])) `shouldBe` True
      refused (RollSaved (Roll (uid 20) [Credit] QTrue NewestFirst 2 0 [] [] (more "more") Nothing)) `shouldBe` False

  describe "what was stored before overflow still reads" $ do
    it "a section and a roll with no overflow" $ do
      (sectionOverflow <$> decode "{\"sectionId\":\"00000000-0000-0000-0000-000000000032\",\"sectionHeading\":\"S\",\"sectionBinding\":{\"tag\":\"BindParagraphs\"},\"sectionQuery\":{\"tag\":\"QTrue\"},\"sectionMaxEntries\":3,\"sectionMaxBullets\":0}") `shouldBe` Just Nothing
      (rollOverflow <$> decode "{\"rollEntry\":\"00000000-0000-0000-0000-000000000014\",\"rollKinds\":[\"Credit\"],\"rollQuery\":{\"tag\":\"QTrue\"},\"rollOrder\":\"MostDaysFirst\",\"rollMax\":12,\"rollMinDays\":2,\"rollPins\":[],\"rollExclusions\":[]}") `shouldBe` Just Nothing
    it "an overflow is its words" $
      encode (Overflow "more") `shouldBe` "{\"overflowWords\":\"more\"}"

  describe "one place for many entries" $ do
    let place = emptyPlace {placeLabel = "Boston"}
        ids = [uid 31, uid 32] :: [Id Entry]
    it "sets the place and leaves the location text" $ do
      let old = build [EntrySaved ((credit 31 2011) {entryLocation = Just "Boston, MA"}), EntrySaved (credit 32 2012), EntrySaved (credit 33 2013)]
          new = applyAll [PlacesSet ids place] old
      map (fmap entryPlace . (`Map.lookup` libEntries new)) [uid 31, uid 32, uid 33] `shouldBe` [Just (Just place), Just (Just place), Just Nothing]
      (Map.lookup (uid 31) (libEntries new) >>= entryLocation) `shouldBe` Just "Boston, MA"
    it "refuses no entries, an unknown entry, an entry twice and a place with no label" $ do
      refused (PlacesSet [] place) `shouldBe` True
      refused (PlacesSet [uid 99] place) `shouldBe` True
      refused (PlacesSet [uid 31, uid 31] place) `shouldBe` True
      refused (PlacesSet ids emptyPlace {placeLabel = " "}) `shouldBe` True
      refused (PlacesSet ids place) `shouldBe` False
