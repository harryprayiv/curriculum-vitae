module Domain.Address (
  placeLine,
  postalLines,
  homeLines,
  regionShort,
  placeProblems,
) where

import Data.Char (isAlpha, isUpper)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, isJust)
import Data.Text (Text)
import qualified Data.Text as T

import Types.Place
import Types.Style (PlaceDetail (..))

-- A place as one line of a document, to the detail the profile's style
-- asks for: "Boston, MA" or "Boston, MA, United States". A part the place
-- does not have is left out. A place with no city and no region prints its
-- country, and a place with none of the three prints its label, so a place
-- never prints as an empty line.
placeLine :: PlaceDetail -> Place -> Text
placeLine detail place =
  case parts of
    [] -> T.strip (placeLabel place)
    _ -> T.intercalate ", " parts
  where
    local = catMaybes [present (placeCity place), regionShort place]
    country = present (placeCountry place)
    parts = case detail of
      CityRegion | not (null local) -> local
      CityRegion -> catMaybes [country]
      CityRegionCountry -> local <> catMaybes [country]

-- The region as documents print it. A United States state or a Canadian
-- province prints as its two-letter postal abbreviation, which is how
-- resumes in both countries write it. Everything else prints as stored.
regionShort :: Place -> Maybe Text
regionShort place = do
  region <- present (placeRegion place)
  let table = case T.toUpper <$> placeCountryCode place of
        Just "US" -> usStates
        Just "CA" -> caProvinces
        _ -> Map.empty
  pure (Map.findWithDefault region (T.toLower region) table)

-- A place as the lines of a postal address: name, street, "City, Region
-- Postcode", country. Lines the place has nothing for are left out.
postalLines :: Place -> [Text]
postalLines place =
  case catMaybes [present (placeName place), present (placeStreet place), locality, present (placeCountry place)] of
    [] -> filter (not . T.null) [T.strip (placeLabel place)]
    found -> found
  where
    cityRegion = T.intercalate ", " (catMaybes [present (placeCity place), regionShort place])
    locality =
      present (Just (T.unwords (filter (not . T.null) [cityRegion, maybe "" T.strip (placePostcode place)])))

-- The user's own address as a document prints it (D56). Hidden prints
-- nothing; City prints one line with no street and no postcode; Full
-- prints the postal lines without the place's name, because the name
-- above them is the user's.
homeLines :: Maybe HomeDetail -> Maybe Place -> [Text]
homeLines detail place = case (detail, place) of
  (Just HomeCity, Just p) -> filter (not . T.null) [placeLine CityRegion p]
  (Just HomeFull, Just p) -> postalLines p {placeName = Nothing}
  _ -> []

-- What is wrong with a place, in words for the user. Empty when nothing
-- is. what names the thing the place belongs to: "entry", "recipient".
placeProblems :: Text -> Place -> [Text]
placeProblems what place =
  concat
    [ [what <> " place needs a label." | T.null (T.strip (placeLabel place))]
    , [ what <> " place: the " <> name <> " is present but empty. Leave it out instead."
      | (name, Just value) <- textParts
      , T.null (T.strip value)
      ]
    , [ what <> " place: the country code must be two capital letters, such as US."
      | Just code <- [placeCountryCode place]
      , not (T.length code == 2 && T.all (\c -> isAlpha c && isUpper c) code)
      ]
    , [ what <> " place: latitude must be between -90 and 90."
      | Just lat <- [placeLat place]
      , lat < -90 || lat > 90
      ]
    , [ what <> " place: longitude must be between -180 and 180."
      | Just lon <- [placeLon place]
      , lon < -180 || lon > 180
      ]
    , [ what <> " place: latitude and longitude come together or not at all."
      | isJust (placeLat place) /= isJust (placeLon place)
      ]
    ]
  where
    textParts =
      [ ("name" :: Text, placeName place)
      , ("street", placeStreet place)
      , ("city", placeCity place)
      , ("region", placeRegion place)
      , ("postcode", placePostcode place)
      , ("country", placeCountry place)
      ]

present :: Maybe Text -> Maybe Text
present value = case T.strip <$> value of
  Just t | not (T.null t) -> Just t
  _ -> Nothing

usStates :: Map.Map Text Text
usStates =
  Map.fromList
    [ ("alabama", "AL"), ("alaska", "AK"), ("arizona", "AZ"), ("arkansas", "AR"), ("california", "CA")
    , ("colorado", "CO"), ("connecticut", "CT"), ("delaware", "DE"), ("district of columbia", "DC")
    , ("florida", "FL"), ("georgia", "GA"), ("hawaii", "HI"), ("idaho", "ID"), ("illinois", "IL")
    , ("indiana", "IN"), ("iowa", "IA"), ("kansas", "KS"), ("kentucky", "KY"), ("louisiana", "LA")
    , ("maine", "ME"), ("maryland", "MD"), ("massachusetts", "MA"), ("michigan", "MI"), ("minnesota", "MN")
    , ("mississippi", "MS"), ("missouri", "MO"), ("montana", "MT"), ("nebraska", "NE"), ("nevada", "NV")
    , ("new hampshire", "NH"), ("new jersey", "NJ"), ("new mexico", "NM"), ("new york", "NY")
    , ("north carolina", "NC"), ("north dakota", "ND"), ("ohio", "OH"), ("oklahoma", "OK"), ("oregon", "OR")
    , ("pennsylvania", "PA"), ("puerto rico", "PR"), ("rhode island", "RI"), ("south carolina", "SC")
    , ("south dakota", "SD"), ("tennessee", "TN"), ("texas", "TX"), ("utah", "UT"), ("vermont", "VT")
    , ("virginia", "VA"), ("washington", "WA"), ("west virginia", "WV"), ("wisconsin", "WI"), ("wyoming", "WY")
    ]

caProvinces :: Map.Map Text Text
caProvinces =
  Map.fromList
    [ ("alberta", "AB"), ("british columbia", "BC"), ("manitoba", "MB"), ("new brunswick", "NB")
    , ("newfoundland and labrador", "NL"), ("northwest territories", "NT"), ("nova scotia", "NS")
    , ("nunavut", "NU"), ("ontario", "ON"), ("prince edward island", "PE"), ("quebec", "QC")
    , ("québec", "QC"), ("saskatchewan", "SK"), ("yukon", "YT")
    ]
