module Test.GazetteerSpec (spec) where

import Data.Text (Text)
import qualified Data.Text as T
import Effectful (runPureEff)
import Test.Hspec

import Domain.Gazetteer
import Effect.Geocode
import Fixture
import Service.ConvertLocations (groupLocations)
import Types.Core
import Types.Place

-- A few lines in the format of the files the Nix build makes, most
-- populous first.
gaz :: Gazetteer
gaz =
  readGazetteer
    ( T.unlines
        [ "5128581\tNew York City\tUS\tNY\t40.71427\t-74.00597\t8804190"
        , "6167865\tToronto\tCA\t08\t43.70643\t-79.39864\t2794356"
        , "4930956\tBoston\tUS\tMA\t42.35843\t-71.05977\t653833"
        , "6077243\tMontr\233al\tCA\t10\t45.50884\t-73.58781\t1762949"
        , "2655138\tBoston\tGB\tENG\t52.97633\t-0.02664\t41340"
        , "4944193\tMilton\tUS\tMA\t42.24954\t-71.06616\t27003"
        , "2642465\tMilton Keynes\tGB\tENG\t52.04172\t-0.75583\t229941"
        , "2950159\tBerlin\tDE\t16\t52.52437\t13.41053\t3426354"
        , "not a city line"
        , "1\tNowhere\tUS\tMA\tnorth\teast\t5"
        ]
    )
    "CA\tCanada\nDE\tGermany\nGB\tUnited Kingdom\nUS\tUnited States\n"
    "US\tMA\tMassachusetts\nUS\tNY\tNew York\nCA\t08\tOntario\nCA\t10\tQuebec\nGB\tENG\tEngland\n"

labels :: Text -> [Text]
labels = map placeLabel . searchCities gaz 8

spec :: Spec
spec = do
  it "reads the lines that are cities and leaves out the rest" $
    gazetteerSize gaz `shouldBe` 8

  describe "folding" $ do
    it "lower-cases, removes accents and turns punctuation into spaces" $ do
      fold "Saint-J\233r\244me" `shouldBe` "saint jerome"
      fold "  Boston,   MA " `shouldBe` "boston ma"
      fold "Stra\223e" `shouldBe` "strasse"

  describe "search" $ do
    it "lists cities named in full before cities that only start with the text" $
      labels "milton" `shouldBe` ["Milton, Massachusetts, United States", "Milton Keynes, England, United Kingdom"]
    it "matches the start of a name" $
      labels "bos" `shouldBe` ["Boston, Massachusetts, United States", "Boston, England, United Kingdom"]
    it "narrows by a region code, a region name, a country code or a country name" $ do
      labels "boston ma" `shouldBe` ["Boston, Massachusetts, United States"]
      labels "Boston, Massachusetts" `shouldBe` ["Boston, Massachusetts, United States"]
      labels "boston gb" `shouldBe` ["Boston, England, United Kingdom"]
      labels "boston united kingdom" `shouldBe` ["Boston, England, United Kingdom"]
      labels "boston uk" `shouldBe` ["Boston, England, United Kingdom"]
      labels "Boston, MA, USA" `shouldBe` ["Boston, Massachusetts, United States"]
    it "reads a name of several words" $
      labels "new york city ny" `shouldBe` ["New York City, New York, United States"]
    it "finds an accented name typed without accents" $
      labels "montreal" `shouldBe` ["Montr\233al, Quebec, Canada"]
    it "gives a city with no known region its country alone" $
      labels "berlin" `shouldBe` ["Berlin, Germany"]
    it "finds nothing for a qualifier that does not fit, or for nothing" $ do
      labels "boston tx" `shouldBe` []
      labels "   " `shouldBe` []
    it "honours the limit" $
      length (searchCities gaz 1 "bos") `shouldBe` 1

  describe "a found place" $
    it "carries city, region, country, code, coordinates and its GeoNames id" $
      case searchCities gaz 1 "milton ma" of
        [p] -> do
          (placeCity p, placeRegion p, placeCountry p, placeCountryCode p) `shouldBe` (Just "Milton", Just "Massachusetts", Just "United States", Just "US")
          (placeLat p, placeLon p) `shouldBe` (Just 42.24954, Just (-71.06616))
          placeSource p `shouldBe` Just "geonames:4944193"
        other -> expectationFailure ("expected one place, got " <> show (length other))

  describe "matching a location written as free text" $ do
    it "accepts only a city named in full" $ do
      map placeLabel (matchLocation gaz 6 "Boston, MA") `shouldBe` ["Boston, Massachusetts, United States"]
      map placeLabel (matchLocation gaz 6 "Boston") `shouldBe` ["Boston, Massachusetts, United States", "Boston, England, United Kingdom"]
      matchLocation gaz 6 "Bost" `shouldBe` []
      matchLocation gaz 6 "Stage 4, Devens" `shouldBe` []

  describe "grouping entries by location text" $ do
    let at n text = (entry n Credit [] Undated) {entryLocation = text}
    it "groups entries with a location and no place, the commonest text first" $ do
      let groups =
            groupLocations
              [ at 1 (Just "Boston, MA")
              , at 2 (Just " Boston, MA ")
              , at 3 (Just "Milton")
              , at 4 Nothing
              , at 5 (Just "  ")
              , (at 6 (Just "Boston, MA")) {entryPlace = Just emptyPlace {placeLabel = "x"}}
              ]
      map (\(text, entries) -> (text, map fst entries)) groups `shouldBe` [("Boston, MA", [uid 1, uid 2]), ("Milton", [uid 3])]

  describe "the place effect" $ do
    it "answers a search from the gazetteer and a very short text with nothing" $ do
      fmap (map placeLabel) (runPureEff (runGeocodePure gaz (searchPlaces "milton ma"))) `shouldBe` Right ["Milton, Massachusetts, United States"]
      runPureEff (runGeocodePure gaz (searchPlaces "m")) `shouldBe` Right []
    it "matches many location texts at once, in the order asked" $
      map (\(t, ps) -> (t, length ps)) (runPureEff (runGeocodePure gaz (matchLocations ["Boston", "Nowhere at all", "Milton, MA"])))
        `shouldBe` [("Boston", 2), ("Nowhere at all", 0), ("Milton, MA", 1)]
