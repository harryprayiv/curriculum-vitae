module Test.ImdbPasteSpec (spec) where

import Data.Aeson (Value (Null))
import qualified Data.List as List
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime (..), fromGregorian)
import Test.Hspec

import Adapter.ImdbPaste
import Domain.ImportDiff (similarEntries)
import Fixture
import Test.ImdbPasteFixture (pasted)
import Types.Core
import Types.Events
import Types.Import
import Types.Json (RawJson (..))

credits :: [PasteCredit]
credits = right (parsePaste pasted)

records :: [RawRecord]
records = right (readPaste pasted)

recordFor :: Text -> RawRecord
recordFor sourceId = just (List.find ((== sourceId) . rawSourceId) records)

creditFor :: Text -> PasteCredit
creditFor title = just (List.find ((== title) . creditTitle) credits)

camera :: Text -> Text
camera title = "Camera and Electrical Department / " <> title

problemsOf :: Text -> [Text]
problemsOf text = either id (const []) (parsePaste text)

-- A block with a heading, then one credit.
oneCredit :: [Text] -> Text
oneCredit body = T.unlines (["Credits", "Camera and Electrical Department"] <> body)

spec :: Spec
spec = do
  describe "the user's real paste" $ do
    it "reads every credit and refuses nothing" $
      length credits `shouldBe` 100
    it "reads credits from every section" $
      List.nub (map creditSection credits)
        `shouldBe` [ "Camera and Electrical Department"
                   , "Cinematographer"
                   , "Color Department"
                   , "Producer"
                   , "Actor"
                   , "Editorial Department"
                   , "Location Management"
                   , "Production Department"
                   ]
    it "gives every credit a different source id" $
      length (List.nub (map rawSourceId records)) `shouldBe` length records
    it "keeps a title found in several sections as separate credits" $
      [rawSourceId r | r <- records, importedTitle (rawFields r) == "May 23rd"]
        `shouldBe` ["Cinematographer / May 23rd", "Color Department / May 23rd", "Producer / May 23rd"]

  describe "credit lines" $ do
    it "reads a series with a span of years and an episode count" $ do
      let c = creditFor "NOS4A2"
      creditType c `shouldBe` Just "TV Series"
      creditJobs c `shouldBe` ["lighting technician", "rigging electrician"]
      creditYears c `shouldBe` Just (YearSpan 2019 2020)
      creditEpisodes c `shouldBe` Just 20
    it "reads a credit with no caption and no year, in post-production" $ do
      let c = creditFor "Weekend Warriors"
      creditJobs c `shouldBe` ["rigging electrician"]
      creditYears c `shouldBe` Nothing
      creditStatus c `shouldBe` Just "Post-production"
    it "reads a caption with no year and a credit with no year" $ do
      let c = creditFor "The Mothership"
      creditJobs c `shouldBe` ["lighting technician"]
      creditYears c `shouldBe` Nothing
    it "reads a credit with no rating" $
      creditJobs (creditFor "Certainly Never") `shouldBe` ["gaffer"]
    it "reads a credit with a rating but no caption" $ do
      let c = creditFor "Rook"
      creditType c `shouldBe` Just "Short"
      creditYears c `shouldBe` Just (OneYear 2011)

  describe "glued jobs" $ do
    it "splits two jobs" $
      splitJobs "lighting technicianrigging electrician" `shouldBe` ["lighting technician", "rigging electrician"]
    it "splits three jobs when the first is not a known job" $
      splitJobs "assistant cameragaffergrip" `shouldBe` ["assistant camera", "gaffer", "grip"]
    it "splits after a capitalised job" $
      splitJobs "Cinematographerco-cinematographer" `shouldBe` ["Cinematographer", "co-cinematographer"]
    it "splits after a note in parentheses" $
      splitJobs "lighting technician (uncredited)rigging electrician" `shouldBe` ["lighting technician (uncredited)", "rigging electrician"]
    it "does not split a job with spaces in it" $
      splitJobs "rigging electric gang boss" `shouldBe` ["rigging electric gang boss"]
    it "does not split a job with a note" $
      splitJobs "rigging electric (as Harry E. Pray IV)" `shouldBe` ["rigging electric (as Harry E. Pray IV)"]

  describe "mapping" $ do
    it "describes the jobs, the episodes and the status" $ do
      importedDescription (rawFields (recordFor (camera "NOS4A2"))) `shouldBe` "lighting technician, rigging electrician (20 episodes)"
      importedDescription (rawFields (recordFor (camera "Defending Jacob"))) `shouldBe` "lighting technician (1 episode)"
      importedDescription (rawFields (recordFor (camera "Weekend Warriors"))) `shouldBe` "rigging electrician (post-production)"
    it "keeps IMDb's notes in the description" $
      importedDescription (rawFields (recordFor (camera "The New Mutants"))) `shouldBe` "rigging electric: Weymouth"
    it "tags roles without their notes, in lower case" $ do
      rawTags (recordFor (camera "The New Mutants")) `shouldBe` [(Role, "rigging electric"), (Industry, "film")]
      rawTags (recordFor (camera "The Catcher Was a Spy")) `shouldBe` [(Role, "electric"), (Industry, "film")]
      rawTags (recordFor "Cinematographer / Anthony's Room")
        `shouldBe` [(Role, "cinematographer"), (Role, "co-cinematographer"), (Industry, "film")]
    it "tags series as television and television movies as film" $ do
      lookup Industry (rawTags (recordFor (camera "The Gilded Age"))) `shouldBe` Just "television"
      lookup Industry (rawTags (recordFor (camera "Empire State"))) `shouldBe` Just "television"
      lookup Industry (rawTags (recordFor (camera "Bunker Hill"))) `shouldBe` Just "film"
    it "maps years to January" $ do
      importedDates (rawFields (recordFor (camera "Elementary")))
        `shouldBe` Dated (YearMonth 2012 1) (Until (YearMonth 2014 1))
      importedDates (rawFields (recordFor (camera "Free Guy")))
        `shouldBe` Dated (YearMonth 2021 1) (Until (YearMonth 2021 1))
      importedDates (rawFields (recordFor (camera "Weekend Warriors"))) `shouldBe` Undated
    it "maps an open span to present" $
      fmap (map (importedDates . rawFields)) (readPaste (oneCredit ["Show", "TV Series", "gaffer", "2024–"]))
        `shouldBe` Right [Dated (YearMonth 2024 1) Present]
    it "has no URL, because copied text carries no links" $
      importedUrl (rawFields (recordFor (camera "Ted"))) `shouldBe` Nothing

  describe "source ids" $ do
    let twin title year = PasteCredit 1 "Actor" title Nothing ["self"] (Just (OneYear year)) Nothing Nothing
    it "adds the years when two credits in a section share a title" $
      sourceIds [twin "Ghostbusters" 1984, twin "Ghostbusters" 2016]
        `shouldBe` ["Actor / Ghostbusters / 1984", "Actor / Ghostbusters / 2016"]
    it "numbers credits that still collide" $
      sourceIds [twin "Ghostbusters" 2016, twin "Ghostbusters" 2016]
        `shouldBe` ["Actor / Ghostbusters / 2016 / 1", "Actor / Ghostbusters / 2016 / 2"]

  describe "refusals" $ do
    it "refuses an empty paste" $
      readPaste "Credits\nCollapse below\n" `shouldBe` Left "The paste holds no credits."
    it "refuses a credit before any heading" $
      problemsOf "Some Film\ngaffer\n2020\n"
        `shouldBe` ["Line 1 (\"Some Film\") comes before any section heading. Copy from the first heading, such as \"Camera and Electrical Department\"."]
    it "refuses a line that is not a title type" $
      problemsOf (oneCredit ["Some Film", "Miniseries", "gaffer", "2020"])
        `shouldBe` ["Line 4 (\"Miniseries\") in the credit for \"Some Film\" is not a title type IMDb uses. If it is a section heading, the heading list in Adapter.ImdbPaste is missing it."]
    it "refuses a credit with no job" $
      problemsOf (oneCredit ["Some Film", "6.1", "2020"])
        `shouldBe` ["Line 3 (\"Some Film\"): the credit for \"Some Film\" has no job line."]
    it "refuses a line after the year that is not a status or an episode count" $
      problemsOf (oneCredit ["Some Film", "gaffer", "2020", "Boston"])
        `shouldBe` ["Line 6 (\"Boston\") in the credit for \"Some Film\" is not a year, a production status or an episode count."]
    it "refuses the whole paste when one credit is wrong" $ do
      let broken = pasted <> "\nSome Film\nMiniseries\ngaffer\n2020\n"
      either (T.isPrefixOf "The pasted credits could not be read, so nothing was staged.") (const False) (readPaste broken)
        `shouldBe` True
    it "reads a credit titled like a heading as a credit" $
      fmap (map creditTitle) (parsePaste (oneCredit ["Some Film", "gaffer", "2020", "", "Producer", "TV Series", "producer", "2021"]))
        `shouldBe` Right ["Some Film", "Producer"]
    it "accepts a heading with IMDb's credit count after it" $
      fmap (map creditSection) (parsePaste "Actor (22 credits)\nSome Film\nself\n2020\n")
        `shouldBe` Right ["Actor"]

  describe "similar entries" $ do
    let fields title dates = ImportedFields title Nothing Nothing Nothing dates Nothing "" []
        dated y z = Dated (YearMonth y 1) (Until (YearMonth z 1))
        named n title dates = (entry n Credit [] dates) {entryTitle = title}
        at = UTCTime (fromGregorian 2026 12 19) 0
        linked =
          SourceLink (uid 21) "imdb" "tt1:cinematographer" (fields "May 23rd" (dated 2014 2014)) (RawJson Null) at
        lib =
          build
            [ EntrySaved (named 20 "Don't Look Up" (dated 2021 2021))
            , EntrySaved (named 21 "May 23rd" (dated 2014 2014))
            , EntrySaved (named 22 "Elementary" (dated 2012 2019))
            , EntrySaved ((named 23 "Ted" (dated 2012 2012)) {entryKind = Project})
            , SourceLinked linked
            ]
        found title dates = map similarEntry (similarEntries lib Credit (fields title dates))
    it "matches a title that differs only in case and punctuation" $
      found "dont look up" (dated 2021 2021) `shouldBe` [uid 20]
    it "matches when the years overlap" $
      found "Elementary" (dated 2012 2014) `shouldBe` [uid 22]
    it "does not match when the years do not overlap" $
      found "Don't Look Up" (dated 2015 2015) `shouldBe` []
    it "matches an undated record on title alone" $
      found "Don't Look Up" Undated `shouldBe` [uid 20]
    it "does not match an entry of another kind" $
      found "Ted" (dated 2012 2012) `shouldBe` []
    it "names the adapter an entry is already linked to" $
      map similarLinkedTo (similarEntries lib Credit (fields "May 23rd" (dated 2014 2014))) `shouldBe` [Just "imdb"]
