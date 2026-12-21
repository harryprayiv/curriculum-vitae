module Utils.Format
  ( formatDates
  , formatDay
  , parseDay
  , dayText
  , monthText
  , parseMonth
  , itemRefText
  , joinWith'
  , rollLine
  ) where

import Prelude

import Data.Array (index)
import Data.Date (Date, exactDate)
import Data.Date as Date
import Data.Enum (fromEnum, toEnum)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String (Pattern(..), joinWith, split)
import Data.String as String
import Types.Compose (RollItem)
import Types.Core (DateRange(..), ItemRef(..), RangeEnd(..), YearMonth, unId)

months :: Array String
months = [ "Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec" ]

month :: YearMonth -> String
month ym = case ym.ymMonth of
  Nothing -> show ym.ymYear
  Just m -> fromMaybe "" (index months (m - 1)) <> " " <> show ym.ymYear

-- The same wording as the backend's Render.Html and the Typst templates:
-- "Mar 2020 to Present", "Mar 2020" for a single month, "2014" for a
-- single year-only date, empty when undated.
formatDates :: DateRange -> String
formatDates = case _ of
  Undated -> ""
  Dated start Present -> month start <> " to Present"
  Dated start (Until finish)
    | finish == start -> month start
    | otherwise -> month start <> " to " <> month finish

-- A YYYY-MM-DD date that names a real day. 2026-02-30 is not one.
parseDay :: String -> Maybe Date
parseDay text = case split (Pattern "-") (String.trim text) of
  [ y, m, d ] -> do
    yy <- Int.fromString y >>= toEnum
    mm <- Int.fromString m >>= toEnum
    dd <- Int.fromString d >>= toEnum
    exactDate yy mm dd
  _ -> Nothing

-- A date as YYYY-MM-DD.
dayText :: Date -> String
dayText date =
  show (fromEnum (Date.year date)) <> "-" <> pad (fromEnum (Date.month date)) <> "-" <> pad (fromEnum (Date.day date))
  where
  pad n = (if n < 10 then "0" else "") <> show n

-- "December 19, 2026", the same wording as the backend's share page and
-- the Typst templates. Text that is not a date is shown as it is.
formatDay :: String -> String
formatDay text = case parseDay text of
  Nothing -> text
  Just date ->
    fromMaybe "" (index longMonths (fromEnum (Date.month date) - 1))
      <> " "
      <> show (fromEnum (Date.day date))
      <> ", "
      <> show (fromEnum (Date.year date))

longMonths :: Array String
longMonths =
  [ "January", "February", "March", "April", "May", "June", "July", "August", "September", "October", "November", "December" ]

-- A date as the editor's text box shows it: 2020-03, or 2014 for a
-- year-only date.
monthText :: YearMonth -> String
monthText ym = show ym.ymYear <> case ym.ymMonth of
  Nothing -> ""
  Just m -> "-" <> (if m < 10 then "0" else "") <> show m

-- YYYY-MM, or YYYY for a year-only date.
parseMonth :: String -> Maybe YearMonth
parseMonth text = case split (Pattern "-") (String.trim text) of
  [ y ] -> do
    ymYear <- Int.fromString y
    if String.length y == 4 then Just { ymYear, ymMonth: Nothing } else Nothing
  [ y, m ] -> do
    ymYear <- Int.fromString y
    mm <- Int.fromString m
    if mm >= 1 && mm <= 12 then Just { ymYear, ymMonth: Just mm } else Nothing
  _ -> Nothing

itemRefText :: ItemRef -> String
itemRefText = case _ of
  EntryRef i -> "entry " <> unId i
  BulletRef i -> "bullet " <> unId i
  ParagraphRef i -> "paragraph " <> unId i

joinWith' :: String -> Array String -> String
joinWith' = joinWith

-- A roll as one line, the same wording as the share page and the Typst
-- templates: "Patriots Day (2016), Ted 2 (2015)". An undated entry is its
-- title alone.
rollLine :: Array RollItem -> Maybe String -> String
rollLine items more =
  joinWith ", "
    ( (items <#> \i -> if i.riYears == "" then i.riTitle else i.riTitle <> " (" <> i.riYears <> ")")
        <> maybe [] pure more
    )
