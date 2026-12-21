module Test.PhotonSpec (spec) where

import qualified Data.ByteString.Lazy as LBS
import Data.Either (isLeft)
import Effectful (runPureEff)
import Test.Hspec

import Adapter.Photon
import Effect.Geocode
import Fixture (right)
import Types.Place

-- The example answer from Photon's own API documentation
-- (docs/api-v1.md in github.com/komoot/photon), with a third feature
-- added that has a city and a house number.
answer :: LBS.ByteString
answer =
  "{\"type\":\"FeatureCollection\",\"features\":[\
  \{\"properties\":{\"name\":\"Berlin\",\"state\":\"Berlin\",\"country\":\"Germany\",\"countrycode\":\"DE\",\"osm_key\":\"place\",\"osm_value\":\"city\",\"osm_type\":\"N\",\"osm_id\":240109189},\"type\":\"Feature\",\"geometry\":{\"type\":\"Point\",\"coordinates\":[13.3888599,52.5170365]}},\
  \{\"properties\":{\"name\":\"Berlin Olympic Stadium\",\"street\":\"Olympischer Platz\",\"housenumber\":\"3\",\"postcode\":\"14053\",\"state\":\"Berlin\",\"country\":\"Germany\",\"countrycode\":\"DE\",\"osm_key\":\"leisure\",\"osm_value\":\"stadium\",\"osm_type\":\"W\",\"osm_id\":38862723,\"extent\":[13.23727,52.5157151,13.241757,52.5135972]},\"type\":\"Feature\",\"geometry\":{\"type\":\"Point\",\"coordinates\":[13.239514674078611,52.51467945]}},\
  \{\"properties\":{\"name\":\"Milton Public Library\",\"street\":\"Canton Avenue\",\"housenumber\":\"476\",\"postcode\":\"02186\",\"city\":\"Milton\",\"state\":\"Massachusetts\",\"country\":\"United States\",\"countrycode\":\"us\",\"osm_key\":\"amenity\",\"osm_value\":\"library\",\"osm_type\":\"W\",\"osm_id\":1},\"type\":\"Feature\",\"geometry\":{\"type\":\"Point\",\"coordinates\":[-71.08,42.25]}},\
  \{\"properties\":{\"osm_key\":\"x\",\"osm_value\":\"y\"},\"type\":\"Feature\",\"geometry\":{\"type\":\"Point\",\"coordinates\":[0,0]}}\
  \]}"

spec :: Spec
spec = do
  let places = right (readPhoton answer)

  it "reads a city: the name is the city, with region, country and coordinates" $
    case places of
      (berlin : _) -> do
        placeLabel berlin `shouldBe` "Berlin, Germany"
        placeCity berlin `shouldBe` Just "Berlin"
        placeName berlin `shouldBe` Nothing
        placeRegion berlin `shouldBe` Just "Berlin"
        placeCountryCode berlin `shouldBe` Just "DE"
        (placeLat berlin, placeLon berlin) `shouldBe` (Just 52.5170365, Just 13.3888599)
        placeSource berlin `shouldBe` Just "osm:N240109189"
      [] -> expectationFailure "no places"

  it "reads a venue: its name, street with house number, and postcode" $
    case drop 1 places of
      (stadium : _) -> do
        placeName stadium `shouldBe` Just "Berlin Olympic Stadium"
        placeStreet stadium `shouldBe` Just "3 Olympischer Platz"
        placePostcode stadium `shouldBe` Just "14053"
        placeCity stadium `shouldBe` Nothing
      [] -> expectationFailure "no second place"

  it "reads a place inside a city and writes the country code in capitals" $
    case drop 2 places of
      (library : _) -> do
        placeCity library `shouldBe` Just "Milton"
        placeCountryCode library `shouldBe` Just "US"
        placeLabel library `shouldBe` "Milton Public Library, 476 Canton Avenue, Milton, Massachusetts, United States"
      [] -> expectationFailure "no third place"

  it "drops a feature with nothing to show" $
    length places `shouldBe` 3

  it "refuses an answer that is not a Photon result" $ do
    readPhoton "<html>rate limited</html>" `shouldSatisfy` isLeft
    readPhoton "{\"error\":\"x\"}" `shouldSatisfy` isLeft

  it "asks with the query encoded, a limit and a language" $ do
    searchUrl "https://photon.komoot.io" "boston ma" `shouldBe` "https://photon.komoot.io/api?q=boston%20ma&limit=6&lang=en"
    searchUrl "http://localhost:2322" "a&b=c" `shouldBe` "http://localhost:2322/api?q=a%26b%3Dc&limit=6&lang=en"

  it "normalises a query to lower case with single spaces" $
    normalise "  Boston   MA " `shouldBe` "boston ma"

  it "answers a query shorter than three characters with no places" $ do
    runPureEff (runGeocodePure places (searchPlaces "bo")) `shouldBe` Right []
    fmap length (runPureEff (runGeocodePure places (searchPlaces "bos"))) `shouldBe` Right 3
