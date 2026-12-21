module Adapter.Photon (
  searchUrl,
  readPhoton,
) where

import Data.Aeson (FromJSON (..), eitherDecode, withObject, (.:), (.:?))
import qualified Data.ByteString.Lazy as LBS
import Data.Maybe (catMaybes, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Network.HTTP.Types.URI (renderSimpleQuery)
import qualified Data.ByteString.Char8 as BS8

import Types.Place

-- Photon (github.com/komoot/photon, Apache-2.0) is a geocoder built on
-- OpenStreetMap data and made for search as you type. This module is the
-- whole of what the program knows about it: how a search is asked and how
-- its answer is read. Anything that serves Photon's /api route works,
-- including a Photon run at home.

-- The address of a search. base is the server with no trailing slash.
searchUrl :: Text -> Text -> String
searchUrl base query =
  T.unpack base
    <> "/api"
    <> BS8.unpack
      ( renderSimpleQuery
          True
          [ ("q", TE.encodeUtf8 query)
          , ("limit", "6")
          , ("lang", "en")
          ]
      )

-- Photon answers with a GeoJSON FeatureCollection. Each feature becomes a
-- Place; a feature with nothing to show is dropped.
readPhoton :: LBS.ByteString -> Either Text [Place]
readPhoton body = case eitherDecode body of
  Left err -> Left ("The place search answered with something that is not a Photon result: " <> T.pack err)
  Right (Collection features) -> Right (mapMaybe toPlace features)

newtype Collection = Collection [Feature]

instance FromJSON Collection where
  parseJSON = withObject "FeatureCollection" $ \o -> Collection <$> o .: "features"

data Feature = Feature
  { featureName :: Maybe Text
  , featureHouse :: Maybe Text
  , featureStreet :: Maybe Text
  , featureCity :: Maybe Text
  , featureState :: Maybe Text
  , featurePostcode :: Maybe Text
  , featureCountry :: Maybe Text
  , featureCountryCode :: Maybe Text
  , featureOsmType :: Maybe Text
  , featureOsmId :: Maybe Integer
  , featureKind :: Maybe Text
  , featurePoint :: Maybe (Double, Double)
  }

instance FromJSON Feature where
  parseJSON = withObject "Feature" $ \o -> do
    p <- o .: "properties"
    geometry <- o .:? "geometry"
    coordinates <- maybe (pure Nothing) (.:? "coordinates") geometry
    Feature
      <$> p .:? "name"
      <*> p .:? "housenumber"
      <*> p .:? "street"
      <*> p .:? "city"
      <*> p .:? "state"
      <*> p .:? "postcode"
      <*> p .:? "country"
      <*> p .:? "countrycode"
      <*> p .:? "osm_type"
      <*> p .:? "osm_id"
      <*> p .:? "osm_value"
      <*> pure (coordinates >>= point)
    where
      -- GeoJSON order: longitude, then latitude.
      point = \case
        (lon : lat : _) -> Just (lat :: Double, lon :: Double)
        _ -> Nothing

toPlace :: Feature -> Maybe Place
toPlace f
  | T.null label = Nothing
  | otherwise =
      Just
        Place
          { placeLabel = label
          , placeName = if isSettlement then Nothing else featureName f
          , placeStreet = street
          , placeCity = city
          , placeRegion = featureState f
          , placePostcode = featurePostcode f
          , placeCountry = featureCountry f
          , placeCountryCode = T.toUpper <$> featureCountryCode f
          , placeLat = fst <$> inRange
          , placeLon = snd <$> inRange
          , placeSource = source
          }
  where
    -- A city, town or village is its own city: Photon gives it as the
    -- name and leaves city empty.
    isSettlement = featureKind f `elem` map Just ["city", "town", "village", "hamlet", "municipality", "borough", "suburb"]
    city = case featureCity f of
      Just c -> Just c
      Nothing | isSettlement -> featureName f
      Nothing -> Nothing
    -- House number first, as English-language addresses are written. The
    -- user can reorder the line in the editor.
    street = case catMaybes [featureHouse f, featureStreet f] of
      [] -> Nothing
      parts -> Just (T.unwords parts)
    label =
      T.intercalate ", " . dedupe . catMaybes $
        [featureName f, street, city, featureState f, featureCountry f]
    dedupe = foldr (\x seen -> if x `elem` seen then seen else x : seen) []
    inRange = case featurePoint f of
      Just (lat, lon) | abs lat <= 90 && abs lon <= 180 -> Just (lat, lon)
      _ -> Nothing
    source = do
      kind <- featureOsmType f
      number <- featureOsmId f
      pure ("osm:" <> kind <> T.pack (show number))
