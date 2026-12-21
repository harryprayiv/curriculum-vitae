module Test.SkillsPeopleSpec (spec) where

import Data.Aeson (decode)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Data.Time (fromGregorian)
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

rigging, welding :: Id Tag
rigging = uid 15
welding = uid 16

titled :: Word32 -> EntryKind -> Text -> [Id Tag] -> Entry
titled n kind title tags = (entry n kind tags (Dated (yearOnly 2015) (Until (yearOnly 2015)))) {entryTitle = title}

person :: Word32 -> Text -> ReferenceStatus -> [Id Entry] -> Bool -> Person
person n name status linked share =
  Person
    { personId = uid n
    , personName = name
    , personRelationship = "Gaffer on the show"
    , personTitle = Just "Gaffer"
    , personOrganisation = Just "IATSE"
    , personEmail = Just (name <> "@example.org")
    , personPhone = Just "555-0100"
    , personNotes = ""
    , personTags = []
    , personEntries = linked
    , personReference = status
    , personShareContact = share
    }

-- A job carrying haskell (lang) and nix (tool), a credit carrying
-- lighting (skill, group Lighting), and two skills nothing carries:
-- rigging (group Lighting) and welding (no group).
library :: Library
library =
  build
    [ TagCreated (Tag rigging Skill "rigging" (Just "Lighting"))
    , TagCreated (Tag welding Skill "welding" Nothing)
    , EntrySaved (titled 20 Employment "Rigging electrician" [tagHaskell, tagNix])
    , EntrySaved (titled 21 Credit "Ted 2" [tagLighting])
    , PersonSaved (person 70 "ana" (Agreed (fromGregorian 2026 12 1)) [uid 21] False)
    , PersonSaved (person 71 "bo" (Agreed (fromGregorian 2026 11 1)) [] True)
    , PersonSaved (person 72 "cy" NotAsked [uid 21] True)
    ]

entries :: Section
entries = section 50 [Employment, Credit] QTrue 9 9

skills :: Bool -> Int -> Query -> Section
skills evidenced limit query = Section (uid 51) "Skills" (BindSkills [Skill, Tool] evidenced) query limit 0 Nothing

refs :: Section
refs = Section (uid 52) "References" BindReferences QTrue 5 0 Nothing

bodies :: [(Id Tag, Int)] -> [Section] -> [SectionBody]
bodies weights sections =
  map rsBody (rdSections (resolveWith 7 library (resumeProfile sections) (target weights general [general]) Map.empty emptyOverride Nothing))

skillNames :: [SectionBody] -> [(Maybe Text, [Text])]
skillNames bs = [(slGroup l, map skName (slSkills l)) | SkillsBody ls <- bs, l <- ls]

refused :: Library -> DomainEvent -> Bool
refused l e = not (null (decide templates l e))

spec :: Spec
spec = do
  describe "skills sections" $ do
    it "ranks by weight, then evidence, then name, and groups by first appearance" $
      skillNames (bodies [(tagNix, 3)] [entries, skills False 9 QTrue])
        `shouldBe` [(Nothing, ["nix", "welding"]), (Just "Lighting", ["lighting", "rigging"])]
    it "keeps only skills the document backs up when asked" $
      skillNames (bodies [(tagNix, 3)] [entries, skills True 9 QTrue])
        `shouldBe` [(Nothing, ["nix"]), (Just "Lighting", ["lighting"])]
    it "counts evidence only from entries in the document" $
      skillNames (bodies [] [skills True 9 QTrue]) `shouldBe` []
    it "leaves out a skill the target weights below zero" $
      skillNames (bodies [(tagNix, -1)] [entries, skills False 9 QTrue])
        `shouldBe` [(Just "Lighting", ["lighting", "rigging"]), (Nothing, ["welding"])]
    it "keeps the best skills up to the limit" $
      skillNames (bodies [(tagNix, 3)] [entries, skills False 2 QTrue])
        `shouldBe` [(Nothing, ["nix"]), (Just "Lighting", ["lighting"])]
    it "applies the section query to each tag on its own" $
      skillNames (bodies [] [entries, skills False 9 (QNot (QTag tagNix))])
        `shouldBe` [(Just "Lighting", ["lighting", "rigging"]), (Nothing, ["welding"])]
    it "drops a skills section with nothing to show" $
      bodies [] [skills True 9 QTrue] `shouldBe` []

  describe "references sections" $ do
    let resolvedRefs = [r | ReferencesBody rs <- bodies [] [entries, refs], r <- rs]
    it "lists people who agreed, most shared entries first" $
      map refName resolvedRefs `shouldBe` ["ana", "bo"]
    it "names the entries in the document worked on together" $
      map refWorkedOn resolvedRefs `shouldBe` [["Ted 2"], []]
    it "prints contact details only for people who allow them" $
      map (\r -> (refEmail r, refPhone r)) resolvedRefs
        `shouldBe` [(Nothing, Nothing), (Just "bo@example.org", Just "555-0100")]

  describe "commands" $ do
    it "refuses a person linked to an entry that does not exist" $
      refused library (PersonSaved (person 73 "di" NotAsked [uid 99] False)) `shouldBe` True
    it "refuses a blank group" $
      refused library (TagsGrouped [rigging] (Just " ")) `shouldBe` True
    it "groups and ungroups tags" $ do
      fmap tagGroup (Map.lookup welding (libTags (apply (TagsGrouped [welding] (Just "Metal")) library))) `shouldBe` Just (Just "Metal")
      fmap tagGroup (Map.lookup rigging (libTags (apply (TagsGrouped [rigging] Nothing) library))) `shouldBe` Just Nothing
    it "refuses skills and references sections in a cover letter" $ do
      let letter s = (resumeProfile [s]) {profileDocument = CoverLetter}
      refused library (ProfileSaved (letter (skills False 9 QTrue))) `shouldBe` True
      refused library (ProfileSaved (letter refs)) `shouldBe` True
    it "refuses a skills section with no namespace" $
      refused library (ProfileSaved (resumeProfile [Section (uid 51) "Skills" (BindSkills [] False) QTrue 5 0 Nothing])) `shouldBe` True
    it "unlinks a deleted entry from people" $
      fmap personEntries (Map.lookup (uid 70) (libPeople (apply (EntryDeleted (uid 21)) library))) `shouldBe` Just []
    it "counts a person's tag as a use" $
      refused (apply (PersonSaved (person 74 "ed" NotAsked [] False) {personTags = [welding]}) library) (TagDeleted welding)
        `shouldBe` True

  describe "stored tags" $
    it "reads a tag stored before groups existed" $
      decode "{\"tagId\":\"00000000-0000-0000-0000-000000000004\",\"tagNamespace\":\"Skill\",\"tagValue\":\"rigging\"}"
        `shouldBe` Just (Tag (uid 4) Skill "rigging" Nothing)
