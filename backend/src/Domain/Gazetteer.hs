module Domain.Gazetteer (
  Gazetteer,
  City (..),
  emptyGazetteer,
  gazetteerSize,
  readGazetteer,
  searchCities,
  matchLocation,
  cityPlace,
  fold,
) where

import Data.Char (isAlphaNum, isSpace)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Read as TR

import Types.Place

-- A gazetteer is a list of the world's cities, towns and villages held in
-- memory, so a place can be found with no request to any server (D70). It
-- is read once at start from three tab-separated files that the Nix build
-- makes from the GeoNames data (geonames.org, CC BY 4.0):
--
--   cities.tsv     id, name, country code, region code, latitude,
--                  longitude, population; most populous first
--   countries.tsv  country code, name
--   regions.tsv    country code, region code, name
--
-- The data has region names for the United States, Canada and the United
-- Kingdom. A city anywhere else has no region; the user types it.
data City = City
  { cityId :: Text
  , cityName :: Text
  , cityFolded :: Text
  , cityCountryCode :: Text
  , cityRegionCode :: Text
  , cityLat :: Double
  , cityLon :: Double
  }
  deriving stock (Eq, Show)

data Gazetteer = Gazetteer
  { gazCities :: [City]
  , gazCountries :: Map.Map Text Text
  , gazRegions :: Map.Map (Text, Text) Text
  }

emptyGazetteer :: Gazetteer
emptyGazetteer = Gazetteer [] Map.empty Map.empty

gazetteerSize :: Gazetteer -> Int
gazetteerSize = length . gazCities

-- Build a gazetteer from the text of the three files. A line that does
-- not have the columns it should is left out. The cities keep the order
-- of the file, which is most populous first, and every search answers in
-- that order.
readGazetteer :: Text -> Text -> Text -> Gazetteer
readGazetteer cities countries regions =
  Gazetteer
    { gazCities = mapMaybe city (T.lines cities)
    , gazCountries = Map.fromList [(code, name) | [code, name] <- columns countries]
    , gazRegions = Map.fromList [((country, code), name) | [country, code, name] <- columns regions]
    }
  where
    columns = map (T.splitOn "\t") . T.lines
    city line = case T.splitOn "\t" line of
      (ident : name : country : region : lat : lon : _)
        | not (T.null name)
        , Right (latitude, _) <- TR.signed TR.double lat
        , Right (longitude, _) <- TR.signed TR.double lon ->
            Just (City ident name (fold name) country region latitude longitude)
      _ -> Nothing

-- Lower case, accents removed, punctuation turned into spaces, single
-- spaces: "Saint-Jérôme" and "saint jerome" fold to the same text.
fold :: Text -> Text
fold = T.unwords . T.words . T.concatMap one . T.toLower
  where
    one c
      | isAlphaNum c && c < '\x80' = T.singleton c
      | isSpace c = " "
      | otherwise = case Map.lookup c accents of
          Just plain -> plain
          Nothing
            | isAlphaNum c -> T.singleton c
            | otherwise -> " "

accents :: Map.Map Char Text
accents =
  Map.fromList
    ( zip accented (map T.singleton plain)
        <> [('\223', "ss"), ('\230', "ae"), ('\254', "th"), ('\339', "oe")]
    )
  where
    accented = "\224\225\226\227\228\229\231\232\233\234\235\236\237\238\239\240\241\242\243\244\245\246\248\249\250\251\252\253\255\257\259\261\263\265\267\269\271\273\275\277\279\281\283\285\287\289\291\293\297\299\301\303\305\309\311\314\316\318\322\324\326\328\333\335\337\341\343\345\347\349\351\353\355\357\361\363\365\367\369\371\373\375\378\380\382\383\417\432\462\464\466\468\470\472\474\476\479\481\487\489\491\493\496\501\505\507\513\515\517\519\521\523\525\527\529\531\533\535\537\539\543\551\553\555\557\559\561\563"
    plain = "aaaaaaceeeeiiiidnoooooouuuuyyaaaccccddeeeeegggghiiiiijkllllnnnooorrrssssttuuuuuuwyzzzsouaiouuuuuaagkoojgnaaaeeiioorruusthaeooooy"

-- How well a city answers a query. Exact: the query names the city in
-- full. Prefix: the query is the start of the city's name.
data Fit
  = Exact
  | Prefix
  deriving stock (Eq, Ord, Show)

-- The query is read as a city name followed by optional qualifiers, with
-- every way of splitting the words tried: "new york ny" is the city "new
-- york" qualified by "ny". A qualifier fits when it is the start of the
-- city's region code, of a word of its region's name, of its country
-- code or of a word of its country's name. Only a query with no
-- qualifiers may match the start of a name; with qualifiers the name must
-- be complete.
fit :: Gazetteer -> [Text] -> City -> Maybe Fit
fit gaz queryWords city
  | null queryWords = Nothing
  | not (firstWord `T.isPrefixOf` cityFolded city) = Nothing
  | otherwise = case mapMaybe split [1 .. length queryWords] of
      [] -> Nothing
      fits -> Just (minimum fits)
  where
    firstWord = case queryWords of
      (w : _) -> w
      [] -> ""
    split k =
      let name = T.unwords (take k queryWords)
          qualifiers = drop k queryWords
       in if name == cityFolded city && all qualifies qualifiers
            then Just Exact
            else
              if null qualifiers && name `T.isPrefixOf` cityFolded city
                then Just Prefix
                else Nothing
    qualifies q = any (q `T.isPrefixOf`) hints
    hints =
      T.toLower (cityRegionCode city)
        : T.toLower (cityCountryCode city)
        : T.words (maybe "" fold (regionName gaz city))
          <> T.words (maybe "" fold (Map.lookup (cityCountryCode city) (gazCountries gaz)))
          <> aliases (cityCountryCode city)
    -- What people write for two countries whose names they rarely spell
    -- out.
    aliases = \case
      "US" -> ["usa"]
      "GB" -> ["uk", "england", "scotland", "wales"]
      _ -> []

regionName :: Gazetteer -> City -> Maybe Text
regionName gaz city = Map.lookup (cityCountryCode city, cityRegionCode city) (gazRegions gaz)

-- Places for a search box: cities the query names in full first, then
-- cities whose name starts with it, each group most populous first, at
-- most limit of them.
searchCities :: Gazetteer -> Int -> Text -> [Place]
searchCities gaz limit query =
  map (cityPlace gaz) (take limit (exact <> [c | (Prefix, c) <- fits]))
  where
    fits = fitting gaz query
    exact = [c | (Exact, c) <- fits]

-- Places a location written as free text could be, for converting old
-- location texts (D72): only cities the text names in full, most populous
-- first. "Boston, MA" gives Boston in Massachusetts; "Boston" gives every
-- Boston; "Bost" gives nothing.
matchLocation :: Gazetteer -> Int -> Text -> [Place]
matchLocation gaz limit text = map (cityPlace gaz) (take limit [c | (Exact, c) <- fitting gaz text])

fitting :: Gazetteer -> Text -> [(Fit, City)]
fitting gaz query =
  [ (found, city)
  | not (null queryWords)
  , city <- gazCities gaz
  , Just found <- [fit gaz queryWords city]
  ]
  where
    queryWords = T.words (fold query)

-- A city as a Place. The label is "Milton, Massachusetts, United States".
cityPlace :: Gazetteer -> City -> Place
cityPlace gaz city =
  emptyPlace
    { placeLabel = T.intercalate ", " (cityName city : maybe [] pure region <> maybe [] pure country)
    , placeCity = Just (cityName city)
    , placeRegion = region
    , placeCountry = country
    , placeCountryCode = if T.length (cityCountryCode city) == 2 then Just (cityCountryCode city) else Nothing
    , placeLat = Just (cityLat city)
    , placeLon = Just (cityLon city)
    , placeSource = Just ("geonames:" <> cityId city)
    }
  where
    region = regionName gaz city
    country = Map.lookup (cityCountryCode city) (gazCountries gaz)
