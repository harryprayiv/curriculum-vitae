module Types.Style (
  Paper (..),
  Density (..),
  Accent (..),
  FontChoice (..),
  PlaceDetail (..),
  DateStyle (..),
  Style (..),
  defaultStyle,
  StyleSheet (..),
) where

import Data.Aeson (FromJSON, ToJSON)
import Data.OpenApi (ToSchema)
import Data.Text (Text)
import GHC.Generics (Generic)

-- How a Profile wants its documents to look, apart from the template
-- (D57). Every field is a closed set, so a stored style cannot name a
-- colour or a size that no template can draw.
data Paper
  = Letter
  | A4
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data Density
  = Compact
  | Regular
  | Airy
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- The colour of headings and rules. Ink is black: no colour.
data Accent
  = Ink
  | Navy
  | Teal
  | Forest
  | Burgundy
  | Plum
  | Rust
  | Slate
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- TemplateFonts leaves the template's own fonts alone.
data FontChoice
  = TemplateFonts
  | SerifFonts
  | SansFonts
  | MixedFonts
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- How much of an entry's place is printed: "Boston, MA" or
-- "Boston, MA, United States".
data PlaceDetail
  = CityRegion
  | CityRegionCountry
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- How a month is written: "Mar 2020", "March 2020", "03/2020", or the
-- year alone.
data DateStyle
  = MonthShort
  | MonthLong
  | MonthNumeric
  | YearsOnly
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data Style = Style
  { stylePaper :: Paper
  , styleDensity :: Density
  , styleAccent :: Accent
  , styleFonts :: FontChoice
  , stylePlaces :: PlaceDetail
  , styleDates :: DateStyle
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- What a Profile with no style of its own gets. It is what every document
-- looked like before styles existed, so old profiles print as they did.
defaultStyle :: Style
defaultStyle = Style Letter Regular Ink TemplateFonts CityRegion MonthShort

-- A style worked out to the values a renderer needs (D58). Domain.Sheet
-- computes it and it travels in the ResolvedDocument, so the Typst
-- templates, the Deku preview and the HTML export read the same colour,
-- scale and fonts and none of them holds a palette of its own.
--
--   sheetPaper       "us-letter" or "a4", the Typst paper names
--   sheetPageWidth   the paper's width in millimetres, for the preview
--   sheetPageHeight  the paper's height in millimetres
--   sheetScale       1.0 for Regular; text sizes and gaps multiply by it
--   sheetAccent      "#1f3a5f"
--   sheetBodyFont    Nothing leaves the template's own font
--   sheetHeadFont    likewise, for the name and headings
data StyleSheet = StyleSheet
  { sheetPaper :: Text
  , sheetPageWidth :: Double
  , sheetPageHeight :: Double
  , sheetScale :: Double
  , sheetAccent :: Text
  , sheetBodyFont :: Maybe Text
  , sheetHeadFont :: Maybe Text
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)
