module Utils.Format
  ( formatDates
  , monthText
  , parseMonth
  , itemRefText
  , joinWith'
  ) where

import Prelude

import Data.Array (index)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), joinWith, split)
import Data.String as String
import Types.Core (DateRange(..), ItemRef(..), RangeEnd(..), YearMonth, unId)

months :: Array String
months = [ "Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec" ]

month :: YearMonth -> String
month ym = fromMaybe "" (index months (ym.ymMonth - 1)) <> " " <> show ym.ymYear

-- The same wording as the backend's Render.Html and the Typst templates:
-- "Mar 2020 to Present", "Mar 2020" for a single month, empty when undated.
formatDates :: DateRange -> String
formatDates = case _ of
  Undated -> ""
  Dated start Present -> month start <> " to Present"
  Dated start (Until finish)
    | finish == start -> month start
    | otherwise -> month start <> " to " <> month finish

-- A month as the editor's text box shows it: 2020-03.
monthText :: YearMonth -> String
monthText ym = show ym.ymYear <> "-" <> (if ym.ymMonth < 10 then "0" else "") <> show ym.ymMonth

parseMonth :: String -> Maybe YearMonth
parseMonth text = case split (Pattern "-") (String.trim text) of
  [ y, m ] -> do
    ymYear <- Int.fromString y
    ymMonth <- Int.fromString m
    if ymMonth >= 1 && ymMonth <= 12 then Just { ymYear, ymMonth } else Nothing
  _ -> Nothing

itemRefText :: ItemRef -> String
itemRefText = case _ of
  EntryRef i -> "entry " <> unId i
  BulletRef i -> "bullet " <> unId i
  ParagraphRef i -> "paragraph " <> unId i

joinWith' :: String -> Array String -> String
joinWith' = joinWith
