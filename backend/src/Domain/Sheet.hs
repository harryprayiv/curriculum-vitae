module Domain.Sheet (
  styleSheet,
  defaultSheet,
  accentHex,
  dateText,
  monthText,
  bodyFontOf,
  headFontOf,
) where

import Data.Text (Text)
import qualified Data.Text as T

import Types.Core (DateRange (..), RangeEnd (..), YearMonth (..))
import Types.Style

-- A style worked out to the values the renderers need. This is the one
-- place a paper size, a colour or a font family is written down.
styleSheet :: Style -> StyleSheet
styleSheet style =
  StyleSheet
    { sheetPaper = paperName
    , sheetPageWidth = width
    , sheetPageHeight = height
    , sheetScale = case styleDensity style of
        Compact -> 0.92
        Regular -> 1.0
        Airy -> 1.08
    , sheetAccent = accentHex (styleAccent style)
    , sheetBodyFont = bodyFontOf (styleFonts style)
    , sheetHeadFont = headFontOf (styleFonts style)
    }
  where
    (paperName, width, height) = case stylePaper style of
      Letter -> ("us-letter", 215.9, 279.4)
      A4 -> ("a4", 210.0, 297.0)

defaultSheet :: StyleSheet
defaultSheet = styleSheet defaultStyle

-- Dark enough on white for body-size text: each has a contrast ratio
-- above 7 to 1 against white.
accentHex :: Accent -> Text
accentHex = \case
  Ink -> "#111111"
  Navy -> "#1f3a5f"
  Teal -> "#0f4c5c"
  Forest -> "#234f32"
  Burgundy -> "#6b1f2a"
  Plum -> "#4a2a5e"
  Rust -> "#7a3413"
  Slate -> "#37424f"

-- The font families are the ones the font directory ships (CV_FONT_DIR)
-- plus Libertinus Serif, which is built into Typst.
bodyFontOf :: FontChoice -> Maybe Text
bodyFontOf = \case
  TemplateFonts -> Nothing
  SerifFonts -> Just "Source Serif 4"
  SansFonts -> Just "Inter"
  MixedFonts -> Just "Source Serif 4"

headFontOf :: FontChoice -> Maybe Text
headFontOf = \case
  TemplateFonts -> Nothing
  SerifFonts -> Just "Source Serif 4"
  SansFonts -> Just "Inter"
  MixedFonts -> Just "Inter"

-- One point on the calendar in a date style. A year-only point is the
-- year in every style.
monthText :: DateStyle -> YearMonth -> Text
monthText style ym = case (style, ymMonth ym) of
  (YearsOnly, _) -> year
  (_, Nothing) -> year
  (MonthShort, Just m) -> name shortNames m <> " " <> year
  (MonthLong, Just m) -> name longNames m <> " " <> year
  (MonthNumeric, Just m) -> T.justifyRight 2 '0' (T.pack (show m)) <> "/" <> year
  where
    year = T.pack (show (ymYear ym))
    name names m = if m >= 1 && m <= 12 then names !! (m - 1) else ""

-- A date range in a date style: "Mar 2020 to Present", "Mar 2020" when it
-- starts and ends at the same point, empty when undated. With YearsOnly a
-- range inside one year is that year: "2020".
dateText :: DateStyle -> DateRange -> Text
dateText style = \case
  Undated -> ""
  Dated start Present -> monthText style start <> " to Present"
  Dated start (Until finish)
    | monthText style start == monthText style finish -> monthText style start
    | otherwise -> monthText style start <> " to " <> monthText style finish

shortNames :: [Text]
shortNames = ["Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"]

longNames :: [Text]
longNames =
  [ "January", "February", "March", "April", "May", "June"
  , "July", "August", "September", "October", "November", "December"
  ]
