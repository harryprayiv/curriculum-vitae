module Test.ImportSpec (spec) where

import Data.Aeson (Value, object, (.=))
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Data.Time (UTCTime (..), fromGregorian)
import Test.Hspec

import Adapter.GitHub (describeFailure, enoughBudget, languageShares, mapRepository)
import Adapter.Imdb (Basics (..), Principal (..), mapCredit, parseBasics, parsePrincipal)
import Domain.Decide (decideAll)
import Domain.ImportDiff
import Domain.Library
import Fixture
import Types.Core
import Types.Events
import Types.Import

fields :: Text -> Text -> ImportedFields
fields title description =
  ImportedFields title Nothing Nothing Nothing Undated Nothing description []

stateOf :: ImportField -> [FieldDiff] -> [DiffState]
stateOf field diff = [diffState d | d <- diff, diffField d == field]

now :: UTCTime
now = UTCTime (fromGregorian 2026 12 18) 0

repo :: Value
repo =
  object
    [ "id" .= (42 :: Int)
    , "name" .= ("chase" :: Text)
    , "description" .= ("Code compression" :: Text)
    , "html_url" .= ("https://github.com/example/chase" :: Text)
    , "stargazers_count" .= (7 :: Int)
    , "created_at" .= ("2025-03-04T05:06:07Z" :: Text)
    , "pushed_at" .= ("2026-10-01T00:00:00Z" :: Text)
    , "topics" .= (["llm"] :: [Text])
    , "fork" .= False
    ]

spec :: Spec
spec = do
  describe "diff" $ do
    let synced = fields "chase" "old"
    it "is unchanged when current equals incoming" $
      stateOf FieldTitle (diffFields (Just synced) synced synced) `shouldBe` [Unchanged]
    it "sees a source change the user did not touch" $
      stateOf FieldDescription (diffFields (Just synced) synced (fields "chase" "new")) `shouldBe` [SourceChanged]
    it "sees a user edit the source did not change" $
      stateOf FieldDescription (diffFields (Just synced) (fields "chase" "mine") synced) `shouldBe` [UserEdited]
    it "sees a conflict when both changed" $
      stateOf FieldDescription (diffFields (Just synced) (fields "chase" "mine") (fields "chase" "new")) `shouldBe` [Conflict]
    it "treats every difference as a conflict when there is no baseline" $
      stateOf FieldDescription (diffFields Nothing (fields "chase" "mine") (fields "chase" "new")) `shouldBe` [Conflict]
    it "asks for review only for source changes and conflicts" $ do
      needsReview (diffFields (Just synced) (fields "chase" "mine") synced) `shouldBe` False
      needsReview (diffFields (Just synced) synced (fields "chase" "new")) `shouldBe` True

  describe "decisions" $ do
    let staged =
          StagedCandidate (uid 70) (uid 71) "github" "42" Project (fields "chase" "new") [] (object []) CandidateStaged Nothing
        accepted = acceptEvents general (uid 20) [] now staged (fields "chase" "old") []
    it "accepting creates the entry and its link, and the rules accept the events" $ do
      let lib = right (decideAll templates baseLibrary accepted)
      fmap entryTitle (Map.lookup (uid 20) (libEntries lib)) `shouldBe` Just "chase"
      fmap linkSourceId (Map.lookup (uid 20) (libLinks lib)) `shouldBe` Just "42"
    it "a re-import overwrites only the fields named" $ do
      let lib = right (decideAll templates baseLibrary accepted)
          renamed = (entry 20 Project [] Undated) {entryTitle = "Chase, renamed", entryDescription = inGeneral "old"}
          edited = just (Map.lookup (uid 20) (libEntries (apply (EntrySaved renamed) lib)))
          untouched = applyDiffEvents general now staged [] edited
          taken = applyDiffEvents general now staged [FieldDescription] edited
      [e | EntrySaved e <- untouched] `shouldBe` []
      [(entryTitle e, entryDescription e) | EntrySaved e <- taken] `shouldBe` [("Chase, renamed", inGeneral "new")]

  describe "GitHub requests" $ do
    it "names the rate limit and the reset time when no requests are left" $
      describeFailure False 403 (Just 0) (Just 1766160000) Nothing "https://api.github.com/x"
        `shouldBe` "GitHub's rate limit is used up (60 requests an hour without a token). It resets at 16:00 UTC. Set CV_GITHUB_TOKEN_FILE to a file holding a GitHub token to raise it."
    it "does not suggest a token when one is set" $
      describeFailure True 429 (Just 0) Nothing Nothing "https://api.github.com/x"
        `shouldBe` "GitHub's rate limit is used up (5000 requests an hour with a token)."
    it "passes GitHub's own message on for any other refusal" $
      describeFailure False 403 (Just 12) Nothing (Just "Resource not accessible") "https://api.github.com/x"
        `shouldBe` "GitHub answered 403 for https://api.github.com/x: Resource not accessible"
    it "stops before the languages requests when too few are left" $ do
      enoughBudget (Just 40) 41 `shouldBe` False
      enoughBudget (Just 41) 41 `shouldBe` True
      enoughBudget Nothing 41 `shouldBe` True

  describe "GitHub mapping" $ do
    it "keeps languages at ten percent or more, largest first" $
      languageShares [("Nix", 200), ("Haskell", 750), ("Shell", 50)] `shouldBe` [("Haskell", 75), ("Nix", 20)]
    it "maps a repository to the documented fields" $ do
      let record = right (mapRepository repo [("Haskell", 750), ("Nix", 250)])
      rawSourceId record `shouldBe` "42"
      rawKind record `shouldBe` Project
      importedTitle (rawFields record) `shouldBe` "chase"
      importedDates (rawFields record) `shouldBe` Dated (YearMonth 2025 3) (Until (YearMonth 2026 10))
      importedPriority (rawFields record) `shouldBe` Just 7
      importedBullets (rawFields record) `shouldBe` ["Written in Haskell (75%), Nix (25%)"]
      rawTags record `shouldBe` [(Lang, "haskell"), (Lang, "nix"), (Domain, "llm")]

  describe "IMDb datasets" $ do
    it "keeps only the named person's rows" $ do
      parsePrincipal "nm1" ["tt9", "1", "nm1", "camera_department", "\\N", "\\N"] `shouldBe` Just (Principal "tt9" "camera_department" Nothing)
      parsePrincipal "nm1" ["tt9", "1", "nm2", "actor", "\\N", "\\N"] `shouldBe` Nothing
    it "skips the header row and reads years" $ do
      parseBasics ["tconst", "titleType", "primaryTitle", "originalTitle", "isAdult", "startYear", "endYear", "runtimeMinutes", "genres"] `shouldBe` Nothing
      parseBasics ["tt9", "tvSeries", "A Show", "A Show", "0", "2019", "\\N", "45", "Drama"] `shouldBe` Just (Basics "tt9" "tvSeries" "A Show" (Just 2019) Nothing)
    it "maps a credit" $ do
      let record = mapCredit (Basics "tt9" "tvSeries" "A Show" (Just 2019) (Just 2021)) (Principal "tt9" "camera_department" Nothing)
      rawSourceId record `shouldBe` "tt9:camera_department"
      importedDates (rawFields record) `shouldBe` Dated (YearMonth 2019 1) (Until (YearMonth 2021 1))
      rawTags record `shouldBe` [(Role, "camera department"), (Industry, "television")]
