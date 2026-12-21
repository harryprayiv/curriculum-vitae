module Types.Style where

import Prelude

import Data.Maybe (Maybe)
import Data.Tuple (Tuple(..))
import Types.Wire (readEnum)
import Yoga.JSON (class ReadForeign, class WriteForeign, writeImpl)

-- The mirror of the backend's Types.Style. Each set is closed, and each
-- has its values in an array, its wire name and the words the editor
-- shows for it.

data Paper = Letter | A4

derive instance Eq Paper

papers :: Array Paper
papers = [ Letter, A4 ]

paperName :: Paper -> String
paperName = case _ of
  Letter -> "Letter"
  A4 -> "A4"

paperLabel :: Paper -> String
paperLabel = case _ of
  Letter -> "US Letter"
  A4 -> "A4"

instance ReadForeign Paper where
  readImpl = readEnum "Paper" (papers <#> \x -> Tuple (paperName x) x)

instance WriteForeign Paper where
  writeImpl = writeImpl <<< paperName

data Density = Compact | Regular | Airy

derive instance Eq Density

densities :: Array Density
densities = [ Compact, Regular, Airy ]

densityName :: Density -> String
densityName = case _ of
  Compact -> "Compact"
  Regular -> "Regular"
  Airy -> "Airy"

densityLabel :: Density -> String
densityLabel = case _ of
  Compact -> "compact"
  Regular -> "regular"
  Airy -> "airy"

instance ReadForeign Density where
  readImpl = readEnum "Density" (densities <#> \x -> Tuple (densityName x) x)

instance WriteForeign Density where
  writeImpl = writeImpl <<< densityName

data Accent = Ink | Navy | Teal | Forest | Burgundy | Plum | Rust | Slate

derive instance Eq Accent

accents :: Array Accent
accents = [ Ink, Navy, Teal, Forest, Burgundy, Plum, Rust, Slate ]

accentName :: Accent -> String
accentName = case _ of
  Ink -> "Ink"
  Navy -> "Navy"
  Teal -> "Teal"
  Forest -> "Forest"
  Burgundy -> "Burgundy"
  Plum -> "Plum"
  Rust -> "Rust"
  Slate -> "Slate"

-- The colour of each accent, for the swatches in the style editor only.
-- A document's own colour comes from the backend in its style sheet. The
-- values are the backend's Domain.Sheet.accentHex.
accentSwatch :: Accent -> String
accentSwatch = case _ of
  Ink -> "#111111"
  Navy -> "#1f3a5f"
  Teal -> "#0f4c5c"
  Forest -> "#234f32"
  Burgundy -> "#6b1f2a"
  Plum -> "#4a2a5e"
  Rust -> "#7a3413"
  Slate -> "#37424f"

instance ReadForeign Accent where
  readImpl = readEnum "Accent" (accents <#> \x -> Tuple (accentName x) x)

instance WriteForeign Accent where
  writeImpl = writeImpl <<< accentName

data FontChoice = TemplateFonts | SerifFonts | SansFonts | MixedFonts

derive instance Eq FontChoice

fontChoices :: Array FontChoice
fontChoices = [ TemplateFonts, SerifFonts, SansFonts, MixedFonts ]

fontChoiceName :: FontChoice -> String
fontChoiceName = case _ of
  TemplateFonts -> "TemplateFonts"
  SerifFonts -> "SerifFonts"
  SansFonts -> "SansFonts"
  MixedFonts -> "MixedFonts"

fontChoiceLabel :: FontChoice -> String
fontChoiceLabel = case _ of
  TemplateFonts -> "the template's own"
  SerifFonts -> "serif (Source Serif)"
  SansFonts -> "sans-serif (Inter)"
  MixedFonts -> "sans headings, serif text"

instance ReadForeign FontChoice where
  readImpl = readEnum "FontChoice" (fontChoices <#> \x -> Tuple (fontChoiceName x) x)

instance WriteForeign FontChoice where
  writeImpl = writeImpl <<< fontChoiceName

data PlaceDetail = CityRegion | CityRegionCountry

derive instance Eq PlaceDetail

placeDetails :: Array PlaceDetail
placeDetails = [ CityRegion, CityRegionCountry ]

placeDetailName :: PlaceDetail -> String
placeDetailName = case _ of
  CityRegion -> "CityRegion"
  CityRegionCountry -> "CityRegionCountry"

placeDetailLabel :: PlaceDetail -> String
placeDetailLabel = case _ of
  CityRegion -> "Boston, MA"
  CityRegionCountry -> "Boston, MA, United States"

instance ReadForeign PlaceDetail where
  readImpl = readEnum "PlaceDetail" (placeDetails <#> \x -> Tuple (placeDetailName x) x)

instance WriteForeign PlaceDetail where
  writeImpl = writeImpl <<< placeDetailName

data DateStyle = MonthShort | MonthLong | MonthNumeric | YearsOnly

derive instance Eq DateStyle

dateStyles :: Array DateStyle
dateStyles = [ MonthShort, MonthLong, MonthNumeric, YearsOnly ]

dateStyleName :: DateStyle -> String
dateStyleName = case _ of
  MonthShort -> "MonthShort"
  MonthLong -> "MonthLong"
  MonthNumeric -> "MonthNumeric"
  YearsOnly -> "YearsOnly"

dateStyleLabel :: DateStyle -> String
dateStyleLabel = case _ of
  MonthShort -> "Mar 2020"
  MonthLong -> "March 2020"
  MonthNumeric -> "03/2020"
  YearsOnly -> "2020"

instance ReadForeign DateStyle where
  readImpl = readEnum "DateStyle" (dateStyles <#> \x -> Tuple (dateStyleName x) x)

instance WriteForeign DateStyle where
  writeImpl = writeImpl <<< dateStyleName

type Style =
  { stylePaper :: Paper
  , styleDensity :: Density
  , styleAccent :: Accent
  , styleFonts :: FontChoice
  , stylePlaces :: PlaceDetail
  , styleDates :: DateStyle
  }

-- What a profile with no style of its own prints with. The same values as
-- the backend's defaultStyle.
defaultStyle :: Style
defaultStyle =
  { stylePaper: Letter
  , styleDensity: Regular
  , styleAccent: Ink
  , styleFonts: TemplateFonts
  , stylePlaces: CityRegion
  , styleDates: MonthShort
  }

-- A style worked out by the backend to the values a renderer needs.
type StyleSheet =
  { sheetPaper :: String
  , sheetPageWidth :: Number
  , sheetPageHeight :: Number
  , sheetScale :: Number
  , sheetAccent :: String
  , sheetBodyFont :: Maybe String
  , sheetHeadFont :: Maybe String
  }
