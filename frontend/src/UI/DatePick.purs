module UI.DatePick
  ( monthPicker
  , dayPicker
  ) where

import Prelude

import Control.Alt ((<|>))
import Data.Array (concat, index, range, replicate, (..))
import Data.Date (Date, Weekday, canonicalDate, lastDayOfMonth, weekday)
import Data.Date as Date
import Data.Enum (fromEnum, toEnum)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Tuple (Tuple(..))
import Data.Tuple.Nested ((/\))
import Deku.Control (text, text_)
import Deku.Core (Nut)
import Deku.DOM as D
import Deku.DOM.Attributes as DA
import Deku.DOM.Listeners as DL
import Deku.Do as Deku
import Deku.Hooks (useHot, (<#~>))
import Effect (Effect)
import Effect.Now (nowDate)
import FRP.Poll (Poll)
import UI.Field (labelled)
import Utils.Format (dayText, monthText, parseDay, parseMonth)

-- Two date controls. Each is a text box and a calendar that opens under
-- it. The text box stays, because typing 2014-03 is quicker than clicking
-- when the date is known; the calendar is for when it is not.
--
-- The state of each control is three values held as Polls: the text, the
-- year (or month) the calendar is showing, and whether the calendar is
-- open. Everything drawn is derived from those. The owner is told the new
-- text through onChange and never rebuilds the control, so the calendar
-- stays open while the user steps through years.

-- What the calendar shows when it is first opened with no date typed.
type Shown = { year :: Int, month :: Int }

-- A month, or a year alone. The text is YYYY-MM or YYYY, the same text
-- the entry editor has always stored for a date.
monthPicker :: String -> String -> Int -> (String -> Effect Unit) -> Nut
monthPicker label initial thisYear onChange = Deku.do
  setText /\ text' <- useHot initial
  setOpen /\ open <- useHot false
  setYear /\ year <- useHot (maybe thisYear _.ymYear (parseMonth initial))
  let
    choose value = do
      setText value
      onChange value
      setOpen false

    typed value = do
      setText value
      onChange value
      -- Follow what is typed, so opening the calendar shows that year.
      maybe (pure unit) (setYear <<< _.ymYear) (parseMonth value)

    step :: Int -> Nut
    step delta =
      D.button
        [ DA.klass_ "pick-step"
        , DA.xtype_ "button"
        , DA.ariaLabel_ (stepLabel delta "year")
        , DL.click (year <#> \y _ -> setYear (y + delta))
        ]
        [ text_ (stepGlyph delta) ]

    monthButton :: Int -> String -> Nut
    monthButton m name =
      D.button
        [ DA.xtype_ "button"
        , DA.klass (selected <#> \s -> if s == Just m then "pick-cell chosen" else "pick-cell")
        , DL.click (year <#> \y _ -> choose (monthText { ymYear: y, ymMonth: Just m }))
        ]
        [ text_ name ]

    -- The chosen month, when the text names a month in the shown year.
    selected :: Poll (Maybe Int)
    selected = (Tuple <$> text' <*> year) <#> \(Tuple t y) -> do
      ym <- parseMonth t
      if ym.ymYear == y then ym.ymMonth else Nothing
  D.div [ DA.klass_ "pick" ]
    [ labelled label
        [ D.div [ DA.klass_ "pick-box" ]
            [ D.input
                [ DA.xtype_ "text"
                , DA.klass_ "narrow"
                , DA.placeholder_ "YYYY-MM"
                , DA.value text'
                , DL.valueOn_ DL.input typed
                ]
                []
            , toggle open setOpen "Choose a month"
            ]
        ]
    , open <#~> \isOpen ->
        if not isOpen then mempty
        else
          D.div_
            [ backdrop (setOpen false)
            , D.div [ DA.klass_ "pick-pop", DA.role_ "dialog", DA.ariaLabel_ label ]
                [ D.div [ DA.klass_ "pick-head" ]
                    [ step (-10)
                    , step (-1)
                    , D.span [ DA.klass_ "pick-title" ] [ text (show <$> year) ]
                    , step 1
                    , step 10
                    ]
                , D.div [ DA.klass_ "pick-grid months" ] (mapWithMonth monthButton)
                , D.div [ DA.klass_ "pick-foot" ]
                    [ D.button
                        [ DA.klass_ "btn small"
                        , DA.xtype_ "button"
                        , DL.click (year <#> \y _ -> choose (show y))
                        ]
                        [ text (year <#> \y -> "Year only: " <> show y) ]
                    , D.button [ DA.klass_ "btn small", DA.xtype_ "button", DL.click_ \_ -> choose "" ] [ text_ "Clear" ]
                    ]
                ]
            ]
    ]

-- A day. The text is YYYY-MM-DD.
-- today is today's date as YYYY-MM-DD; the calendar opens on its month
-- when the box holds no date.
dayPicker :: String -> String -> String -> (String -> Effect Unit) -> Nut
dayPicker label today' initial onChange = Deku.do
  setText /\ text' <- useHot initial
  setOpen /\ open <- useHot false
  setShown /\ shown <- useHot (maybe { year: 2000, month: 1 } shownOf (parseDay initial <|> parseDay today'))
  let
    choose value = do
      setText value
      onChange value
      setOpen false

    typed value = do
      setText value
      onChange value
      maybe (pure unit) (setShown <<< shownOf) (parseDay value)

    today = nowDate >>= \d -> setShown (shownOf d) *> choose (dayText d)

    step :: Int -> Nut
    step delta =
      D.button
        [ DA.klass_ "pick-step"
        , DA.xtype_ "button"
        , DA.ariaLabel_ (stepLabel delta "month")
        , DL.click (shown <#> \s _ -> setShown (addMonths delta s))
        ]
        [ text_ (stepGlyph delta) ]

    grid :: Shown -> Maybe Date -> Nut
    grid s chosen =
      D.div [ DA.klass_ "pick-grid days" ]
        ( ([ "Mo", "Tu", "We", "Th", "Fr", "Sa", "Su" ] <#> \d -> D.span [ DA.klass_ "pick-weekday" ] [ text_ d ])
            <> (replicate (leadingBlanks s) (D.span_ []))
            <>
              ( range 1 (daysIn s) <#> \d ->
                  let
                    value = dayOf s d
                  in
                    D.button
                      [ DA.xtype_ "button"
                      , DA.klass_ (if value == chosen && chosen /= Nothing then "pick-cell chosen" else "pick-cell")
                      , DL.click_ \_ -> maybe (pure unit) (choose <<< dayText) value
                      ]
                      [ text_ (show d) ]
              )
        )
  D.div [ DA.klass_ "pick" ]
    [ labelled label
        [ D.div [ DA.klass_ "pick-box" ]
            [ D.input
                [ DA.xtype_ "text"
                , DA.klass_ "narrow"
                , DA.placeholder_ "YYYY-MM-DD"
                , DA.value text'
                , DL.valueOn_ DL.input typed
                ]
                []
            , toggle open setOpen "Choose a day"
            ]
        ]
    , open <#~> \isOpen ->
        if not isOpen then mempty
        else
          D.div_
            [ backdrop (setOpen false)
            , D.div [ DA.klass_ "pick-pop", DA.role_ "dialog", DA.ariaLabel_ label ]
                [ D.div [ DA.klass_ "pick-head" ]
                    [ step (-12)
                    , step (-1)
                    , D.span [ DA.klass_ "pick-title" ] [ text (shown <#> \s -> monthName s.month <> " " <> show s.year) ]
                    , step 1
                    , step 12
                    ]
                , (Tuple <$> shown <*> text') <#~> \(Tuple s t) -> grid s (parseDay t)
                , D.div [ DA.klass_ "pick-foot" ]
                    [ D.button [ DA.klass_ "btn small", DA.xtype_ "button", DL.click_ \_ -> today ] [ text_ "Today" ] ]
                ]
            ]
    ]

-- The button beside the text box that opens and closes the calendar.
toggle :: Poll Boolean -> (Boolean -> Effect Unit) -> String -> Nut
toggle open setOpen label =
  D.button
    [ DA.klass_ "pick-toggle"
    , DA.xtype_ "button"
    , DA.ariaLabel_ label
    , DA.title_ label
    , DL.click (open <#> \o _ -> setOpen (not o))
    ]
    [ D.span [ DA.klass_ "pick-icon" ] [] ]

-- Covers the page under an open calendar. A click on it closes the
-- calendar, which is what a click anywhere else is expected to do.
backdrop :: Effect Unit -> Nut
backdrop close = D.div [ DA.klass_ "pick-backdrop", DL.click_ \_ -> close ] []

stepGlyph :: Int -> String
stepGlyph delta
  | delta <= -10 = "«"
  | delta < 0 = "‹"
  | delta >= 10 = "»"
  | otherwise = "›"

stepLabel :: Int -> String -> String
stepLabel delta unit' =
  (if delta < 0 then "Back " else "Forward ") <> show (if delta < 0 then negate delta else delta) <> " " <> unit' <> (if delta == 1 || delta == -1 then "" else "s")

monthNames :: Array String
monthNames = [ "Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec" ]

monthName :: Int -> String
monthName m = fromMaybe "" (index longNames (m - 1))
  where
  longNames =
    [ "January", "February", "March", "April", "May", "June", "July", "August", "September", "October", "November", "December" ]

mapWithMonth :: (Int -> String -> Nut) -> Array Nut
mapWithMonth f = concat ((1 .. 12) <#> \m -> maybe [] (\name -> [ f m name ]) (index monthNames (m - 1)))

shownOf :: Date -> Shown
shownOf d = { year: fromEnum (Date.year d), month: fromEnum (Date.month d) }

-- Step a shown month by a number of months, carrying into the year.
addMonths :: Int -> Shown -> Shown
addMonths delta s =
  let
    total = s.year * 12 + (s.month - 1) + delta
  in
    { year: total / 12, month: total `mod` 12 + 1 }

dayOf :: Shown -> Int -> Maybe Date
dayOf s d = ado
  y <- toEnum s.year
  m <- toEnum s.month
  day <- toEnum d
  in canonicalDate y m day

daysIn :: Shown -> Int
daysIn s = fromMaybe 30 do
  y <- toEnum s.year
  m <- toEnum s.month
  pure (fromEnum (lastDayOfMonth y m))

-- How many empty cells come before day 1 in a week that starts on Monday.
leadingBlanks :: Shown -> Int
leadingBlanks s = maybe 0 (\d -> weekdayIndex (weekday d)) (dayOf s 1)
  where
  weekdayIndex :: Weekday -> Int
  weekdayIndex w = fromEnum w - 1
