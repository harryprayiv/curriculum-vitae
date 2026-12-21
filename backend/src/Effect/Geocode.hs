module Effect.Geocode (
  Geocode (..),
  searchPlaces,
  matchLocations,
  PlaceSource (..),
  GeocodeCache,
  newGeocodeCache,
  loadGazetteer,
  runGeocode,
  runGeocodePure,
  normalise,
) where

import Control.Exception (SomeException, try)
import qualified Data.ByteString as BS
import Data.IORef
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import Effectful
import Effectful.Dispatch.Dynamic
import Network.HTTP.Client (Manager, httpLbs, parseRequest, requestHeaders, responseBody, responseStatus, responseTimeout, responseTimeoutMicro)
import Network.HTTP.Types (statusCode)
import System.FilePath ((</>))

import Adapter.Photon (readPhoton, searchUrl)
import Domain.Gazetteer
import Types.Place (Place)

-- Find places.
--
--   SearchPlaces    places for what the user has typed so far in a place
--                   box
--   MatchLocations  for each location written as free text, the places it
--                   could be. Answered from the local gazetteer only: it
--                   is asked about every old location at once, and that
--                   is never sent to a server.
data Geocode :: Effect where
  SearchPlaces :: Text -> Geocode m (Either Text [Place])
  MatchLocations :: [Text] -> Geocode m [(Text, [Place])]

type instance DispatchOf Geocode = Dynamic

searchPlaces :: (Geocode :> es) => Text -> Eff es (Either Text [Place])
searchPlaces = send . SearchPlaces

matchLocations :: (Geocode :> es) => [Text] -> Eff es [(Text, [Place])]
matchLocations = send . MatchLocations

-- Where places come from (D70).
--
--   LocalPlaces   the gazetteer in memory. No request leaves the machine.
--   PhotonPlaces  a Photon server, asked over HTTP. Only when the
--                 configuration names one.
--   NoPlaces      nowhere: places are entered by hand.
data PlaceSource
  = LocalPlaces Gazetteer
  | PhotonPlaces Text
  | NoPlaces

-- Read the gazetteer's three files from a directory. Left says what could
-- not be read.
loadGazetteer :: FilePath -> IO (Either Text Gazetteer)
loadGazetteer dir = do
  outcome <- try (mapM (BS.readFile . (dir </>)) ["cities.tsv", "countries.tsv", "regions.tsv"])
  pure $ case outcome of
    Left (err :: SomeException) -> Left (T.pack (show err))
    Right [cities, countries, regions] ->
      let gaz = readGazetteer (text cities) (text countries) (text regions)
       in if gazetteerSize gaz == 0 then Left "cities.tsv holds no cities." else Right gaz
    Right _ -> Left "The gazetteer directory could not be read."
  where
    text = TE.decodeUtf8With lenientDecode

-- Answers already received from a Photon server, by normalised query. It
-- is bounded: when it is full it is emptied, which is simple and costs a
-- few repeat lookups. The local gazetteer needs no cache.
newtype GeocodeCache = GeocodeCache (IORef (Map.Map Text [Place]))

newGeocodeCache :: IO GeocodeCache
newGeocodeCache = GeocodeCache <$> newIORef Map.empty

cacheLimit :: Int
cacheLimit = 512

-- Lower case with single spaces, so "Boston  ma" and "boston MA" are one
-- lookup.
normalise :: Text -> Text
normalise = T.unwords . T.words . T.toLower

-- A query shorter than this is answered with no places.
minimumLength :: Int
minimumLength = 2

runGeocode :: (IOE :> es) => Manager -> PlaceSource -> GeocodeCache -> Eff (Geocode : es) a -> Eff es a
runGeocode manager source (GeocodeCache cache) = interpret $ \_ -> \case
  MatchLocations texts -> pure $ case source of
    LocalPlaces gaz -> [(t, matchLocation gaz 6 t) | t <- texts]
    _ -> [(t, []) | t <- texts]
  SearchPlaces typed
    | T.length (normalise typed) < minimumLength -> pure (Right [])
    | otherwise -> case source of
        NoPlaces -> pure (Left "Place search is switched off. Enter the place by hand.")
        LocalPlaces gaz -> pure (Right (searchCities gaz 8 typed))
        PhotonPlaces base -> liftIO $ do
          let query = normalise typed
          known <- Map.lookup query <$> readIORef cache
          case known of
            Just places -> pure (Right places)
            Nothing -> do
              outcome <- try (ask base query)
              case outcome of
                Left (_ :: SomeException) ->
                  pure (Left "The place search could not be reached. Enter the place by hand, or try again.")
                Right (Left reason) -> pure (Left reason)
                Right (Right places) -> do
                  atomicModifyIORef' cache $ \m ->
                    (Map.insert query places (if Map.size m >= cacheLimit then Map.empty else m), ())
                  pure (Right places)
  where
    ask base query = do
      request <- parseRequest (searchUrl base query)
      response <-
        httpLbs
          request
            { requestHeaders = [("User-Agent", "curriculum-vitae/2.1 (self-hosted resume builder)"), ("Accept", "application/json")]
            , responseTimeout = responseTimeoutMicro 6000000
            }
          manager
      let code = statusCode (responseStatus response)
      pure $
        if code == 200
          then readPhoton (responseBody response)
          else Left ("The place search answered " <> T.pack (show code) <> ". Enter the place by hand, or try again later.")

-- For tests: a gazetteer and nothing else.
runGeocodePure :: Gazetteer -> Eff (Geocode : es) a -> Eff es a
runGeocodePure gaz = interpret $ \_ -> \case
  SearchPlaces typed -> pure (Right (if T.length (normalise typed) < minimumLength then [] else searchCities gaz 8 typed))
  MatchLocations texts -> pure [(t, matchLocation gaz 6 t) | t <- texts]
