module Effect.Geocode (
  Geocode (..),
  searchPlaces,
  GeocodeCache,
  newGeocodeCache,
  runGeocodePhoton,
  runGeocodePure,
  normalise,
) where

import Control.Exception (SomeException, try)
import Data.IORef
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Effectful
import Effectful.Dispatch.Dynamic
import Network.HTTP.Client (Manager, httpLbs, parseRequest, requestHeaders, responseBody, responseStatus, responseTimeout, responseTimeoutMicro)
import Network.HTTP.Types (statusCode)

import Adapter.Photon (readPhoton, searchUrl)
import Types.Place (Place)

-- Look a place up by what the user has typed so far.
data Geocode :: Effect where
  SearchPlaces :: Text -> Geocode m (Either Text [Place])

type instance DispatchOf Geocode = Dynamic

searchPlaces :: (Geocode :> es) => Text -> Eff es (Either Text [Place])
searchPlaces = send . SearchPlaces

-- Answers already received, by normalised query. It is bounded: when it
-- is full it is emptied, which is simple and costs a few repeat lookups.
newtype GeocodeCache = GeocodeCache (IORef (Map.Map Text [Place]))

newGeocodeCache :: IO GeocodeCache
newGeocodeCache = GeocodeCache <$> newIORef Map.empty

cacheLimit :: Int
cacheLimit = 512

-- Lower case with single spaces, so "Boston  ma" and "boston MA" are one
-- lookup.
normalise :: Text -> Text
normalise = T.unwords . T.words . T.toLower

-- Search a Photon server. The backend makes the request, not the browser,
-- so the geocoder sees the server's address and never the user's browser,
-- and the editor page loads nothing from outside.
--
-- A query shorter than three characters is answered with no places and no
-- request. Each distinct query is asked once and remembered. With no
-- server configured every search is refused with a message that says so.
runGeocodePhoton :: (IOE :> es) => Manager -> Maybe Text -> GeocodeCache -> Eff (Geocode : es) a -> Eff es a
runGeocodePhoton manager server (GeocodeCache cache) = interpret $ \_ -> \case
  SearchPlaces typed -> liftIO $ do
    let query = normalise typed
    case server of
      _ | T.length query < 3 -> pure (Right [])
      Nothing -> pure (Left "Place search is switched off (CV_GEOCODER_URL is off). Type the place by hand.")
      Just base -> do
        known <- Map.lookup query <$> readIORef cache
        case known of
          Just places -> pure (Right places)
          Nothing -> do
            outcome <- try (ask base query)
            case outcome of
              Left (_ :: SomeException) ->
                pure (Left "The place search could not be reached. Type the place by hand, or try again.")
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
            { requestHeaders = [("User-Agent", "curriculum-vitae/2.0 (self-hosted resume builder)"), ("Accept", "application/json")]
            , responseTimeout = responseTimeoutMicro 6000000
            }
          manager
      let code = statusCode (responseStatus response)
      pure $
        if code == 200
          then readPhoton (responseBody response)
          else Left ("The place search answered " <> T.pack (show code) <> ". Type the place by hand, or try again later.")

-- For tests: a fixed answer for every query of three characters or more.
runGeocodePure :: [Place] -> Eff (Geocode : es) a -> Eff es a
runGeocodePure places = interpret $ \_ -> \case
  SearchPlaces typed -> pure (Right (if T.length (normalise typed) < 3 then [] else places))
