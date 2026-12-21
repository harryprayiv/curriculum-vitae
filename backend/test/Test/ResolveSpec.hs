module Test.ResolveSpec (spec) where

import qualified Data.Map.Strict as Map
import Data.Time (fromGregorian)
import qualified Hedgehog as H
import qualified Hedgehog.Gen as Gen
import Test.Hspec
import Test.Hspec.Hedgehog (hedgehog)

import Domain.Library
import Domain.Resolve
import Fixture
import Types.Compose
import Types.Core
import Types.Events
import Types.Id (Id)

ym :: Int -> Int -> YearMonth
ym = inMonth

-- Three jobs and a project. 20 is current, 21 ended in 2019, 22 in 2015.
events :: [DomainEvent]
events =
  [ EntrySaved (entry 20 Employment [tagHaskell] (Dated (ym 2020 1) Present))
  , EntrySaved (entry 21 Employment [tagLighting] (Dated (ym 2016 1) (Until (ym 2019 6))))
  , EntrySaved (entry 22 Employment [tagHaskell, tagNix] (Dated (ym 2012 1) (Until (ym 2015 6))))
  , EntrySaved (entry 23 Project [tagNix] Undated)
  , BulletSaved (bullet 30 20 [])
  , BulletSaved (bullet 31 20 [tagNix])
  , BulletSaved (bullet 32 20 [tagLighting])
  , BulletSaved (bullet 33 20 [tagSenior])
  ]

lib :: Library
lib = build events

run :: Library -> [Section] -> Target -> [(ItemRef, Mark)] -> RenderOverride -> ResolvedDocument
run l sections t marks override = resolveWith 7 l (resumeProfile sections) t (Map.fromList marks) override Nothing

recipient :: Recipient
recipient = Recipient "Tweag" "Haskell Engineer" Nothing (fromGregorian 2026 12 19) Nothing

entryIds :: ResolvedDocument -> [[Id Entry]]
entryIds doc = [map reId es | s <- rdSections doc, EntriesBody es <- [rsBody s]]

bulletIds :: ResolvedDocument -> [Id Bullet]
bulletIds doc = [rbId b | s <- rdSections doc, EntriesBody es <- [rsBody s], e <- es, b <- reBullets e]

plain :: Target
plain = target [] general [general]

spec :: Spec
spec = do
  let jobs q n b = section 50 [Employment] q n b

  it "filters by kind and by the section query" $ do
    entryIds (run lib [jobs (QTag tagHaskell) 9 9] plain [] emptyOverride) `shouldBe` [[uid 20, uid 22]]

  it "never includes an excluded item" $
    entryIds (run lib [jobs QTrue 9 9] plain [(EntryRef (uid 20), Excluded)] emptyOverride)
      `shouldBe` [[uid 21, uid 22]]

  it "ranks by score, then recency, then id" $ do
    -- No weights: all scores are zero, so recency decides.
    entryIds (run lib [jobs QTrue 9 9] plain [] emptyOverride) `shouldBe` [[uid 20, uid 21, uid 22]]
    -- Lighting weighted: 21 leads; 20 and 22 tie on zero and fall to recency.
    entryIds (run lib [jobs QTrue 9 9] (target [(tagLighting, 5)] general [general]) [] emptyOverride)
      `shouldBe` [[uid 20, uid 21, uid 22]]
    entryIds (run lib [jobs QTrue 9 9] (target [(tagNix, 5), (tagHaskell, -9)] general [general]) [] emptyOverride)
      `shouldBe` [[uid 21, uid 20, uid 22]]

  it "adds the best eligible bullet score to its entry, never a negative one" $ do
    let doc = run lib [jobs QTrue 9 9] (target [(tagLighting, 5)] general [general]) [] emptyOverride
    [reScore e | s <- rdSections doc, EntriesBody es <- [rsBody s], e <- es] `shouldBe` [5, 5, 0]
    let negative = run lib [jobs QTrue 9 9] (target [(tagLighting, -5)] general [general]) [] emptyOverride
    [reScore e | s <- rdSections negative, EntriesBody es <- [rsBody s], e <- es, reId e == uid 20] `shouldBe` [0]

  it "ranks by priority before recency" $ do
    let boosted = apply (EntrySaved (entry 22 Employment [tagHaskell, tagNix] (Dated (ym 2012 1) (Until (ym 2015 6)))) {entryPriority = Just 3}) lib
    entryIds (run boosted [jobs QTrue 9 9] plain [] emptyOverride) `shouldBe` [[uid 22, uid 20, uid 21]]

  it "puts pins first and trims to the limit" $ do
    let doc = run lib [jobs QTrue 2 9] plain [(EntryRef (uid 22), Pinned)] emptyOverride
    entryIds doc `shouldBe` [[uid 22, uid 20]]
    rdWarnings doc `shouldBe` []

  it "keeps every pin and warns when pins exceed the limit" $ do
    let marks = [(EntryRef (uid 20), Pinned), (EntryRef (uid 21), Pinned), (EntryRef (uid 22), Pinned)]
        doc = run lib [jobs QTrue 2 9] plain marks emptyOverride
    entryIds doc `shouldBe` [[uid 20, uid 21, uid 22]]
    rdWarnings doc `shouldBe` [PinsExceedEntryLimit (uid 50) 3 2]

  it "a pin cannot admit an item the query rejects, and says so" $ do
    let doc = run lib [jobs (QTag tagHaskell) 9 9] plain [(EntryRef (uid 21), Pinned)] emptyOverride
    entryIds doc `shouldBe` [[uid 20, uid 22]]
    rdWarnings doc `shouldBe` [IneffectivePin (EntryRef (uid 21))]

  it "admits untagged bullets and bullets whose tags with the entry's satisfy the query" $ do
    -- Query: haskell AND NOT lighting. Bullet 32 carries lighting.
    let query = QAnd [QTag tagHaskell, QNot (QTag tagLighting)]
    bulletIds (run lib [jobs query 1 9] plain [] emptyOverride) `shouldBe` [uid 30, uid 31, uid 33]

  it "ranks bullets by score then by their order in the entry, and trims" $
    bulletIds (run lib [jobs (QTag tagHaskell) 1 2] (target [(tagSenior, 2)] general [general]) [] emptyOverride)
      `shouldBe` [uid 33, uid 30]

  it "chooses the preferred register, then the fallback chain, then the default" $ do
    let text reg = Variant reg
        withVariants =
          apply
            (BulletSaved (bullet 31 20 [tagNix]) {bulletText = [text general "g", text film "f"]})
            (apply (BulletSaved (bullet 30 20 []) {bulletText = [text general "g", text software "s"]}) lib)
        doc = run withVariants [jobs (QTag tagHaskell) 1 2] (target [] software [film, general]) [] emptyOverride
    [resolvedText (rbText b) | s <- rdSections doc, EntriesBody es <- [rsBody s], e <- es, b <- reBullets e]
      `shouldBe` ["s", "f"]

  it "drops sections that end up empty" $
    rdSections (run lib [section 51 [Award] QTrue 9 9, jobs QTrue 9 9] plain [] emptyOverride)
      `shouldSatisfy` ((== [uid 50]) . map rsId)

  it "applies the render override without reordering by score" $ do
    let sections = [jobs QTrue 9 9, section 51 [Project] QTrue 9 9]
    map rsId (rdSections (run lib sections plain [] (RenderOverride [uid 51] []))) `shouldBe` [uid 51, uid 50]
    map rsId (rdSections (run lib sections plain [] (RenderOverride [] [uid 50]))) `shouldBe` [uid 51]
    map rsId (rdSections (run lib sections (target [(tagNix, 99)] general [general]) [] emptyOverride))
      `shouldBe` [uid 50, uid 51]

  describe "placeholders" $ do
    it "fills company and role and leaves other braces alone" $
      fillPlaceholders (Just recipient) "Applying for {role} at {company}; set {x, y}."
        `shouldBe` ("Applying for Haskell Engineer at Tweag; set {x, y}.", [], [])
    it "reports a known placeholder with no value and keeps it as written" $
      fillPlaceholders (Just recipient) "Dear {contact},"
        `shouldBe` ("Dear {contact},", ["contact"], [])
    it "reports every placeholder as unfilled when there is no recipient" $
      fillPlaceholders Nothing "{role} at {company}"
        `shouldBe` ("{role} at {company}", ["role", "company"], [])
    it "reports an unknown name" $
      fillPlaceholders (Just recipient) "Hello {compnay}"
        `shouldBe` ("Hello {compnay}", [], ["compnay"])
    it "treats a blank value as absent" $
      fillPlaceholders (Just recipient {recipientContact = Just "  "}) "{contact}"
        `shouldBe` ("{contact}", ["contact"], [])
    it "fills the selected bullet texts and warns per item" $ do
      let withPlaceholder =
            apply (BulletSaved (bullet 30 20 []) {bulletText = inGeneral "Built tools like {company} uses"}) lib
          sections = [jobs (QTag tagHaskell) 1 1]
          filled = resolveWith 7 withPlaceholder (resumeProfile sections) plain Map.empty emptyOverride (Just recipient)
          unfilled = resolveWith 7 withPlaceholder (resumeProfile sections) plain Map.empty emptyOverride Nothing
          texts doc = [resolvedText (rbText b) | s <- rdSections doc, EntriesBody es <- [rsBody s], e <- es, b <- reBullets e]
      texts filled `shouldBe` ["Built tools like Tweag uses"]
      rdWarnings filled `shouldBe` []
      rdWarnings unfilled `shouldBe` [UnfilledPlaceholder (BulletRef (uid 30)) "company"]

  it "is a function of the library, not of the order events arrived in" $ hedgehog $ do
    shuffled <- H.forAll (Gen.shuffle (take 4 events))
    let other = build (shuffled <> drop 4 events)
        sections = [jobs QTrue 2 2, section 51 [Project] QTrue 9 9]
        t = target [(tagNix, 2), (tagLighting, -1)] general [general]
    run other sections t [] emptyOverride H.=== run lib sections t [] emptyOverride
