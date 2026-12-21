module Types.Place where

import Prelude

import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Types.Wire (readEnum)
import Yoga.JSON (class ReadForeign, class WriteForeign, writeImpl)

-- The mirror of the backend's Types.Place.

-- A place as a structured address. placeLabel is the one line the user
-- picked or typed. A place found through the place search also carries
-- coordinates and placeSource, the geocoder's own reference for it.
type Place =
  { placeLabel :: String
  , placeName :: Maybe String
  , placeStreet :: Maybe String
  , placeCity :: Maybe String
  , placeRegion :: Maybe String
  , placePostcode :: Maybe String
  , placeCountry :: Maybe String
  , placeCountryCode :: Maybe String
  , placeLat :: Maybe Number
  , placeLon :: Maybe Number
  , placeSource :: Maybe String
  }

emptyPlace :: Place
emptyPlace =
  { placeLabel: ""
  , placeName: Nothing
  , placeStreet: Nothing
  , placeCity: Nothing
  , placeRegion: Nothing
  , placePostcode: Nothing
  , placeCountry: Nothing
  , placeCountryCode: Nothing
  , placeLat: Nothing
  , placeLon: Nothing
  , placeSource: Nothing
  }

-- Where the place boxes get their places: nowhere, the gazetteer on the
-- backend's own machine, or a server the configuration names.
data PlaceSearchKind = SearchOff | SearchLocal | SearchRemote

derive instance Eq PlaceSearchKind

instance ReadForeign PlaceSearchKind where
  readImpl = readEnum "PlaceSearch" [ Tuple "SearchOff" SearchOff, Tuple "SearchLocal" SearchLocal, Tuple "SearchRemote" SearchRemote ]

-- How much of the user's own address a document prints.
data HomeDetail = HomeHidden | HomeCity | HomeFull

derive instance Eq HomeDetail

homeDetails :: Array HomeDetail
homeDetails = [ HomeHidden, HomeCity, HomeFull ]

homeDetailName :: HomeDetail -> String
homeDetailName = case _ of
  HomeHidden -> "HomeHidden"
  HomeCity -> "HomeCity"
  HomeFull -> "HomeFull"

homeDetailLabel :: HomeDetail -> String
homeDetailLabel = case _ of
  HomeHidden -> "not printed"
  HomeCity -> "city and region only"
  HomeFull -> "the full postal address"

instance ReadForeign HomeDetail where
  readImpl = readEnum "HomeDetail" (homeDetails <#> \d -> Tuple (homeDetailName d) d)

instance WriteForeign HomeDetail where
  writeImpl = writeImpl <<< homeDetailName
