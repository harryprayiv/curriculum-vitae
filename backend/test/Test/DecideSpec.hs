module Test.DecideSpec (spec) where

import qualified Data.Map.Strict as Map
import Test.Hspec

import Domain.Decide
import Domain.Library
import Fixture
import Types.Compose
import Types.Core
import Types.Events

refused :: Library -> DomainEvent -> Bool
refused lib = not . null . decide templates lib

accepted :: Library -> DomainEvent -> Bool
accepted lib = null . decide templates lib

spec :: Spec
spec = do
  let job = entry 20 Employment [tagHaskell] (Dated (inMonth 2020 1) Present)
      withJob = build [EntrySaved job, BulletSaved (bullet 30 20 [tagNix])]

  describe "registers" $ do
    it "refuses deleting the default register" $
      refused baseLibrary (RegisterDeleted general) `shouldBe` True
    it "refuses a second default register" $
      refused baseLibrary (RegisterSaved (Register (uid 9) "other" True)) `shouldBe` True
    it "refuses deleting a register a variant uses" $ do
      let lib = build [EntrySaved job {entryDescription = [Variant general "x", Variant software "y"]}]
      refused lib (RegisterDeleted software) `shouldBe` True
      accepted lib (RegisterDeleted film) `shouldBe` True

  describe "tags" $ do
    it "refuses an item tag that has no Tag record" $
      refused baseLibrary (EntrySaved job {entryTags = [uid 999]}) `shouldBe` True
    it "refuses a duplicate value in one namespace, ignoring case" $
      refused baseLibrary (TagCreated (Tag (uid 14) Lang "Haskell" Nothing)) `shouldBe` True
    it "allows the same value in another namespace" $
      accepted baseLibrary (TagCreated (Tag (uid 14) Skill "haskell" Nothing)) `shouldBe` True
    it "refuses deleting a tag in use and allows merging it" $ do
      refused withJob (TagDeleted tagHaskell) `shouldBe` True
      accepted withJob (TagMerged tagHaskell tagNix) `shouldBe` True
    it "merge rewrites items, weights and queries, then removes the tag" $ do
      let profile = resumeProfile [section 50 [Employment] (QAnd [QTag tagHaskell]) 5 5]
          lib =
            apply (TagMerged tagHaskell tagNix) $
              build
                [ EntrySaved job
                , ProfileSaved profile
                , TargetSaved (target [(tagHaskell, 3)] general [general])
                ]
      fmap entryTags (Map.lookup (uid 20) (libEntries lib)) `shouldBe` Just [tagNix]
      Map.member tagHaskell (libTags lib) `shouldBe` False
      fmap (map weightTag . targetWeights) (Map.lookup (uid 200) (libTargets lib)) `shouldBe` Just [tagNix]
      fmap (map sectionQuery . profileSections) (Map.lookup (uid 100) (libProfiles lib))
        `shouldBe` Just [QAnd [QTag tagNix]]
      tagUses tagHaskell lib `shouldBe` 0

  describe "variants" $ do
    it "needs exactly one default register variant" $ do
      refused withJob (BulletSaved (bullet 31 20 []) {bulletText = [Variant software "x"]}) `shouldBe` True
      refused withJob (BulletSaved (bullet 31 20 []) {bulletText = [Variant general "x", Variant general "y"]}) `shouldBe` True
    it "allows at most one variant per other register" $
      refused withJob (BulletSaved (bullet 31 20 []) {bulletText = [Variant general "x", Variant software "y", Variant software "z"]})
        `shouldBe` True
    it "lets an entry have an empty description but not a bullet an empty text" $ do
      accepted baseLibrary (EntrySaved job) `shouldBe` True
      refused withJob (BulletSaved (bullet 31 20 []) {bulletText = [Variant general " "]}) `shouldBe` True

  describe "dates" $ do
    it "refuses an end before the start" $
      refused baseLibrary (EntrySaved job {entryDates = Dated (inMonth 2020 5) (Until (inMonth 2020 4))}) `shouldBe` True
    it "refuses month 13" $
      refused baseLibrary (EntrySaved job {entryDates = Dated (inMonth 2020 13) Present}) `shouldBe` True

  describe "bullets" $ do
    it "belong to one entry for good" $ do
      let lib = build [EntrySaved job, EntrySaved (entry 21 Project [] Undated), BulletSaved (bullet 30 20 [])]
      refused lib (BulletSaved (bullet 30 21 [])) `shouldBe` True
    it "are removed with their entry" $ do
      let lib = apply (EntryDeleted (uid 20)) withJob
      Map.null (libBullets lib) `shouldBe` True
    it "can be reordered by saving the entry but not added or dropped" $ do
      let lib = build [EntrySaved job, BulletSaved (bullet 30 20 []), BulletSaved (bullet 31 20 [])]
      accepted lib (EntrySaved job {entryBullets = [uid 31, uid 30]}) `shouldBe` True
      refused lib (EntrySaved job {entryBullets = [uid 31]}) `shouldBe` True

  describe "profiles and targets" $ do
    it "keeps paragraphs out of resumes and entries out of letters" $ do
      let bad = (resumeProfile []) {profileSections = [Section (uid 50) "S" BindParagraphs QTrue 3 0 Nothing]}
      refused baseLibrary (ProfileSaved bad) `shouldBe` True
      refused baseLibrary (ProfileSaved (resumeProfile [section 50 [Employment] QTrue 3 3]) {profileDocument = CoverLetter})
        `shouldBe` True
    it "needs the fallback chain to end in the default register" $ do
      refused baseLibrary (TargetSaved (target [] software [film])) `shouldBe` True
      accepted baseLibrary (TargetSaved (target [] software [film, general])) `shouldBe` True
    it "refuses pinning a paragraph in a resume" $ do
      let lib =
            build
              [ ProfileSaved (resumeProfile [section 50 [Employment] QTrue 3 3])
              , TargetSaved (target [] general [general])
              , ParagraphSaved (Paragraph (uid 60) "Opening" [] (inGeneral "Dear reader") Nothing)
              ]
      refused lib (MarkSet (uid 100) (uid 200) (ParagraphRef (uid 60)) (Just Pinned)) `shouldBe` True

  describe "applying tags in bulk" $ do
    let other = entry 21 Project [] Undated
        lib = build [EntrySaved job, EntrySaved other, BulletSaved (bullet 30 20 [tagNix])]
        tagsOf l i = itemTags l i
    it "adds to every item and keeps the tags it already has first" $ do
      let changed = apply (TagsApplied [EntryRef (uid 20), EntryRef (uid 21), BulletRef (uid 30)] [tagNix, tagLighting] []) lib
      tagsOf changed (EntryRef (uid 20)) `shouldBe` [tagHaskell, tagNix, tagLighting]
      tagsOf changed (EntryRef (uid 21)) `shouldBe` [tagNix, tagLighting]
      tagsOf changed (BulletRef (uid 30)) `shouldBe` [tagNix, tagLighting]
    it "removes from every item that has the tag and leaves the rest" $ do
      let changed = apply (TagsApplied [EntryRef (uid 20), EntryRef (uid 21)] [] [tagHaskell]) lib
      tagsOf changed (EntryRef (uid 20)) `shouldBe` []
      tagsOf changed (EntryRef (uid 21)) `shouldBe` []
    it "refuses an item or a tag that does not exist" $ do
      refused lib (TagsApplied [EntryRef (uid 99)] [tagNix] []) `shouldBe` True
      refused lib (TagsApplied [EntryRef (uid 20)] [uid 999] []) `shouldBe` True
    it "refuses a tag both added and removed, and an empty change" $ do
      refused lib (TagsApplied [EntryRef (uid 20)] [tagNix] [tagNix]) `shouldBe` True
      refused lib (TagsApplied [EntryRef (uid 20)] [] []) `shouldBe` True
      refused lib (TagsApplied [] [tagNix] []) `shouldBe` True
