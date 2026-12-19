module Domain.WorkMatch (
  workGroups,
  groupKeyOf,
  productionWords,
  titleWords,
  matchReason,
) where

import Data.Char (isAlphaNum, isDigit, isLower, isUpper)
import qualified Data.List as List
import qualified Data.Map.Strict as Map
import Data.Ord (Down (..), comparing)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (Day, toGregorian)

import Domain.Library (Library (..))
import Types.Core
import Types.Work

-- The work log screen's groups and the suggestions for each (D47).
--
-- Days are grouped by production with case, spaces and punctuation
-- ignored, so "Liesure" and "liesure" are one group. Days with no
-- production form one group of their own. A group's label is the spelling
-- its days use most, the alphabetically first on a tie. Groups are ordered
-- by their last day, most recent first, then by key; days within a group by
-- date, then call time, then id.
--
-- Suggestions are made only while a group has unassigned days, and only
-- for a named production:
--   1. entries other days of the group already count toward, the entry
--      with the most such days first;
--   2. credits, employment and projects whose title matches the
--      production (matchReason) and whose dates could hold the group's
--      days: shooting runs up to three years before the release year a
--      credit carries, so an entry dated from year s to year e can hold
--      days from s - 3 to e. An undated entry can hold any day.
--      In title order, then by id.
workGroups :: Library -> [WorkGroup]
workGroups lib =
  List.sortBy (comparing (\g -> (Down (groupLast g), groupKey g))) (map build (Map.toList grouped))
  where
    grouped =
      Map.fromListWith
        (flip (<>))
        [(groupKeyOf d, [d]) | d <- Map.elems (libWorkDays lib)]

    build (key, ds) =
      let sorted = List.sortBy (comparing (\d -> (workDate d, workCall d, workDayId d))) ds
          label
            | T.null key = "No production named"
            | otherwise = commonest [p | d <- sorted, Just p <- [workProduction d]]
          firstDay = workDate (head' sorted)
          lastDay = workDate (last' sorted)
       in WorkGroup
            { groupKey = key
            , groupLabel = label
            , groupDays = map workDayId sorted
            , groupFirst = firstDay
            , groupLast = lastDay
            , groupSuggestions =
                if T.null key || all ((/= Unassigned) . workAttribution) sorted
                  then []
                  else suggestions label sorted firstDay lastDay
            }

    suggestions label ds firstDay lastDay =
      let counted =
            Map.fromListWith (+) [(e, 1 :: Int) | d <- ds, CountsToward e <- [workAttribution d]]
          remembered =
            [ Suggestion e SameProduction
            | (e, _) <- List.sortBy (comparing (\(e, n) -> (Down n, e))) (Map.toList counted)
            , Map.member e (libEntries lib)
            ]
          named =
            [ Suggestion (entryId e) reason
            | e <- List.sortBy (comparing (\x -> (entryTitle x, entryId x))) (Map.elems (libEntries lib))
            , entryKind e `elem` [Credit, Employment, Project]
            , Map.notMember (entryId e) counted
            , Just reason <- [matchReason label (entryTitle e)]
            , couldHold (entryDates e) (yearOf firstDay) (yearOf lastDay)
            ]
       in remembered <> named

    head' = \case
      (x : _) -> x
      [] -> error "workGroups: a group is never empty"
    last' xs = head' (reverse xs)

-- The grouping key of a day: its production squashed, or empty.
groupKeyOf :: WorkDay -> Text
groupKeyOf d = maybe "" (T.toLower . T.filter isAlphaNum) (workProduction d)

commonest :: [Text] -> Text
commonest names =
  case List.sortBy (comparing (\(n, c) -> (Down c, n))) (Map.toList (Map.fromListWith (+) [(n, 1 :: Int) | n <- names])) of
    ((n, _) : _) -> n
    [] -> ""

yearOf :: Day -> Integer
yearOf d = let (y, _, _) = toGregorian d in y

couldHold :: DateRange -> Integer -> Integer -> Bool
couldHold range firstYear lastYear = case range of
  Undated -> True
  Dated start end ->
    let from = fromIntegral (ymYear start) - 3
        to = case end of
          Present -> lastYear
          Until finish -> fromIntegral (ymYear finish)
     in from <= lastYear && firstYear <= to

-- Whether a production name, as a call-time log writes it, names an entry
-- title.
--
--   TitleMatches   every word of the production is a word of the title.
--                  Production words come from splitting at spaces,
--                  punctuation, lower-to-upper case changes and
--                  letter-digit changes ("ThePerfectCoupleS1" gives the,
--                  perfect, couple, s1); season words such as "S04" and
--                  the words the, a, an, of and and are dropped. Title
--                  words come from splitting at spaces and punctuation
--                  other than apostrophes and asterisks, which are removed
--                  ("Don't" gives dont, "F**k" gives fk).
--   InitialsMatch  the production is one word of two or more capital
--                  letters, optionally followed by a season word, and it
--                  spells the first letters of the title's words, with or
--                  without the small words ("KCFH" for "Kevin Can F**k
--                  Himself", "DLU" for "Don't Look Up").
matchReason :: Text -> Text -> Maybe SuggestReason
matchReason production title
  | not (null wanted), all (`elem` have) wanted = Just TitleMatches
  | Just letters <- acronym
  , letters `elem` [T.concat (map (T.take 1) have), T.concat (map (T.take 1) (filter (`notElem` smallWords) have))] =
      Just InitialsMatch
  | otherwise = Nothing
  where
    wanted = filter (`notElem` smallWords) (filter (not . isSeason) (productionWords production))
    have = titleWords title
    acronym = case filter (not . T.null) (T.split (not . isAlphaNum) production) of
      [word] | T.length word >= 2, T.all isUpper word -> Just (T.toLower word)
      [word, season] | T.length word >= 2, T.all isUpper word, isSeason (T.toLower season) -> Just (T.toLower word)
      _ -> Nothing

smallWords :: [Text]
smallWords = ["the", "a", "an", "of", "and"]

isSeason :: Text -> Bool
isSeason w = case T.uncons w of
  Just ('s', digits) -> not (T.null digits) && T.all isDigit digits
  _ -> w == "season"

productionWords :: Text -> [Text]
productionWords = concatMap (map T.toLower . camel) . filter (not . T.null) . T.split (not . isAlphaNum)
  where
    camel word = case T.unpack word of
      [] -> []
      (c : cs) -> map T.pack (go [c] cs)
    go cur [] = [reverse cur]
    go cur@(prev : _) (c : cs)
      | isLower prev && isUpper c = reverse cur : go [c] cs
      | isDigit prev /= isDigit c && not (isUpper prev && isDigit c && seasonStart cur) = reverse cur : go [c] cs
      | otherwise = go (c : cur) cs
    go [] (c : cs) = go [c] cs
    -- Keep "S1" and "S04" together as one season word.
    seasonStart cur = reverse cur `elem` ["S", "s"]

titleWords :: Text -> [Text]
titleWords =
  filter (not . T.null)
    . map (T.toLower . T.filter isAlphaNum)
    . T.split (\c -> not (isAlphaNum c || c == '\'' || c == '\x2019' || c == '*'))
