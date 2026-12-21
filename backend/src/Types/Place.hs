module Types.Place (
  Place (..),
  emptyPlace,
  HomeDetail (..),
) where

import Data.Aeson (FromJSON, ToJSON)
import Data.OpenApi (ToSchema)
import Data.Text (Text)
import GHC.Generics (Generic)

-- A place as a structured address (D55). Every part is optional except
-- placeLabel, the one line the user picked or typed, which is what the
-- editor shows. A place found through the place search carries the parts
-- the geocoder returned, its coordinates and placeSource, the geocoder's
-- own reference for it ("osm:N240109189"). A place typed by hand has
-- whatever parts the user filled in and no source.
--
-- placeStreet is the house number and street as one line, in the order the
-- user wants it printed.
data Place = Place
  { placeLabel :: Text
  , placeName :: Maybe Text
  , placeStreet :: Maybe Text
  , placeCity :: Maybe Text
  , placeRegion :: Maybe Text
  , placePostcode :: Maybe Text
  , placeCountry :: Maybe Text
  , placeCountryCode :: Maybe Text
  , placeLat :: Maybe Double
  , placeLon :: Maybe Double
  , placeSource :: Maybe Text
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

emptyPlace :: Place
emptyPlace = Place "" Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing

-- How much of the user's own address a document prints (D56). The home
-- address is personal, so the default is to print none of it.
data HomeDetail
  = HomeHidden
  | HomeCity
  | HomeFull
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)
