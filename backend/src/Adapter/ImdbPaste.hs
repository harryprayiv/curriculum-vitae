module Adapter.ImdbPaste (
  PasteCredit (..),
  Years (..),
  readPaste,
  parsePaste,
  splitJobs,
  roleOf,
  mapPaste,
  sourceIds,
) where

import Data.Aeson (object, (.=))
import Data.Char (isDigit, isLetter, isSpace)
import qualified Data.List as List
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import Text.Read (readMaybe)

import Types.Core
import Types.Import

-- Credits copied by hand from the user's own IMDb credits page and pasted
-- into the import form. No program reads IMDb's site: the user copies the
-- text in a browser, and this module reads that text.
--
-- The copied text is a run of blocks separated by blank lines. A block is
-- one credit, optionally preceded by IMDb's page furniture ("Credits",
-- "Collapse below") and by a section heading ("Camera and Electrical
-- Department"). A credit is these lines in this order, those in brackets
-- optional:
--
--   [poster caption]  "Names in Title (2023)" or "Title (2023)"
--   title
--   [rating]          "6.2"
--   [title type]      "TV Series", "Short", ...
--   jobs              one line; IMDb glues several jobs together with no
--                     separator, as in "lighting technicianrigging electrician"
--   [years]           "2023", "2019–2020"
--   [status]          "Post-production"
--   [episodes]        "9 episodes"
--
-- Anything that does not fit is an error naming the line, and one error
-- refuses the whole paste. Nothing is guessed.

data Years
  = OneYear Int
  | YearSpan Int Int
  | FromYear Int
  deriving stock (Eq, Show)

data PasteCredit = PasteCredit
  { creditLine :: Int
  , creditSection :: Text
  , creditTitle :: Text
  , creditType :: Maybe Text
  , creditJobs :: [Text]
  , creditYears :: Maybe Years
  , creditStatus :: Maybe Text
  , creditEpisodes :: Maybe Int
  }
  deriving stock (Eq, Show)

type Numbered = (Int, Text)

-- The whole import: parse, then map. The error text lists every block that
-- could not be read.
readPaste :: Text -> Either Text [RawRecord]
readPaste text = case parsePaste text of
  Left problems ->
    Left
      ( "The pasted credits could not be read, so nothing was staged. "
          <> T.intercalate " " problems
      )
  Right [] -> Left "The paste holds no credits."
  Right credits -> Right (mapPaste credits)

parsePaste :: Text -> Either [Text] [PasteCredit]
parsePaste text =
  case foldl step (Nothing, [], []) (blocks text) of
    (_, problems@(_ : _), _) -> Left (reverse problems)
    (_, [], credits) -> Right (reverse credits)
  where
    step (section, problems, credits) block =
      case dropWhile (isChrome . snd) block of
        [] -> (section, problems, credits)
        rest -> case readBlock section rest of
          Left problem -> (section, problem : problems, credits)
          Right (section', Nothing) -> (section', problems, credits)
          Right (section', Just credit) -> (section', problems, credit : credits)

-- Lines numbered from 1, split at blank lines.
blocks :: Text -> [[Numbered]]
blocks text = go (zip [1 ..] (map (T.dropWhileEnd isSpace) (T.lines text)))
  where
    go [] = []
    go ls =
      let (block, rest) = break (T.null . T.strip . snd) (dropWhile (T.null . T.strip . snd) ls)
       in if null block then [] else block : go rest

-- A block that starts with a section heading switches the section. The
-- heading is taken as one only when the lines after it read as a credit, or
-- when nothing follows it; a credit whose title happens to be "Producer" is
-- read whole.
readBlock :: Maybe Text -> [Numbered] -> Either Text (Maybe Text, Maybe PasteCredit)
readBlock section block@((n, first) : rest)
  | Just heading <- headingOf first =
      case rest of
        [] -> Right (Just heading, Nothing)
        _ -> case readCredit heading rest of
          Right credit -> Right (Just heading, Just credit)
          Left headed -> case section of
            Just current | Right credit <- readCredit current block -> Right (section, Just credit)
            _ -> Left headed
  | otherwise = case section of
      Nothing ->
        Left (lineRef n first <> " comes before any section heading. Copy from the first heading, such as \"Camera and Electrical Department\".")
      Just current -> (\credit -> (section, Just credit)) <$> readCredit current block
readBlock section [] = Right (section, Nothing)

readCredit :: Text -> [Numbered] -> Either Text PasteCredit
readCredit section lines' = case lines' of
  (n0, l0) : (_, l1) : more
    | isCaptionOf l0 l1 -> credit n0 l1 more
  (n0, l0) : more -> credit n0 l0 more
  [] -> Left "An empty block."
  where
    credit n title rest
      | isFurniture title = Left (lineRef n title <> " is where a title should be.")
      | otherwise = do
          let (middle, tailLines) = break (isTail . snd) rest
          (kind, jobLine) <- case dropWhile (isRating . snd) middle of
            [(_, job)] -> Right (Nothing, job)
            [(m, kind), (_, job)]
              | isTitleType kind -> Right (Just kind, job)
              | otherwise -> Left (lineRef m kind <> " in the credit for \"" <> title <> "\" is not a title type IMDb uses. If it is a section heading, the heading list in Adapter.ImdbPaste is missing it.")
            [] -> Left (lineRef n title <> ": the credit for \"" <> title <> "\" has no job line.")
            (m, extra) : _ -> Left (lineRef m extra <> " in the credit for \"" <> title <> "\" is one line more than a credit has.")
          if isTitleType jobLine || isRating jobLine
            then Left (lineRef n title <> ": the credit for \"" <> title <> "\" has no job line.")
            else do
              (years, status, episodes) <- readTail title tailLines
              Right
                PasteCredit
                  { creditLine = n
                  , creditSection = section
                  , creditTitle = title
                  , creditType = kind
                  , creditJobs = splitJobs jobLine
                  , creditYears = years
                  , creditStatus = status
                  , creditEpisodes = episodes
                  }

    readTail title = go (Nothing, Nothing, Nothing)
      where
        go acc [] = Right acc
        go (y, s, e) ((m, l) : ls)
          | Just years <- yearsOf l, isNothing y = go (Just years, s, e) ls
          | isStatus l, isNothing s = go (y, Just l, e) ls
          | Just count <- episodesOf l, isNothing e = go (y, s, Just count) ls
          | otherwise = Left (lineRef m l <> " in the credit for \"" <> title <> "\" is not a year, a production status or an episode count.")

    isTail l = isJust (yearsOf l) || isStatus l || isJust (episodesOf l)

lineRef :: Int -> Text -> Text
lineRef n l = "Line " <> T.pack (show n) <> " (\"" <> T.take 60 l <> "\")"

-- The poster's alt text: the title, or "Names in Title", either one with a
-- trailing parenthesis such as "(2023)".
isCaptionOf :: Text -> Text -> Bool
isCaptionOf caption title = base == title || (" in " <> title) `T.isSuffixOf` base
  where
    base = case T.breakOnEnd " (" caption of
      (front, inside)
        | not (T.null front), ")" `T.isSuffixOf` inside -> T.dropEnd 2 front
      _ -> caption

-- A line that cannot be a title.
isFurniture :: Text -> Bool
isFurniture l = isRating l || isTitleType l || isStatus l || isJust (yearsOf l) || isJust (episodesOf l)

isRating :: Text -> Bool
isRating l = case T.splitOn "." l of
  [whole, tenth]
    | T.length tenth == 1
    , T.all isDigit (whole <> tenth)
    , Just value <- readMaybe (T.unpack whole) ->
        (value :: Int) <= 10 && not (T.null whole)
  _ -> False

yearsOf :: Text -> Maybe Years
yearsOf l = case T.split (`elem` ['–', '-']) (T.strip l) of
  [y] -> OneYear <$> year y
  [y, ""] -> FromYear <$> year y
  [y, z] -> YearSpan <$> year y <*> year z
  _ -> Nothing
  where
    year t
      | T.length t == 4, T.all isDigit t = readMaybe (T.unpack t)
      | otherwise = Nothing

episodesOf :: Text -> Maybe Int
episodesOf l = case T.words l of
  [count, word] | word `elem` ["episode", "episodes"] -> readMaybe (T.unpack count)
  _ -> Nothing

isStatus :: Text -> Bool
isStatus l = T.toLower l `elem` statuses
  where
    statuses = ["announced", "in development", "pre-production", "filming", "post-production", "completed", "script"]

isTitleType :: Text -> Bool
isTitleType l = T.toLower l `Map.member` titleTypes

-- Each title type IMDb shows, and the industry tag it maps to.
titleTypes :: Map.Map Text Text
titleTypes =
  Map.fromList
    [ ("tv series", "television")
    , ("tv mini series", "television")
    , ("tv special", "television")
    , ("tv short", "television")
    , ("tv episode", "television")
    , ("tv pilot", "television")
    , ("tv movie", "film")
    , ("short", "film")
    , ("video", "film")
    , ("music video", "film")
    , ("video game", "games")
    , ("podcast series", "podcast")
    , ("podcast episode", "podcast")
    ]

isChrome :: Text -> Bool
isChrome l = T.toLower (T.strip l) `elem` ["credits", "collapse below", "expand below", "collapse all", "expand all", "edit", "see all", "previous", "upcoming", "in development"]

-- A section heading, with or without IMDb's count after it, as in
-- "Actor (22 credits)".
headingOf :: Text -> Maybe Text
headingOf l
  | T.toLower bare `elem` map T.toLower headings = Just bare
  | otherwise = Nothing
  where
    bare = case T.breakOn " (" l of
      (front, count) | " credit" `T.isInfixOf` count -> T.strip front
      _ -> T.strip l

headings :: [Text]
headings =
  [ "Actor"
  , "Actress"
  , "Self"
  , "Archive Footage"
  , "Archive Sound"
  , "Director"
  , "Writer"
  , "Producer"
  , "Composer"
  , "Cinematographer"
  , "Editor"
  , "Casting Director"
  , "Production Designer"
  , "Art Director"
  , "Set Decorator"
  , "Costume Designer"
  , "Production Manager"
  , "Production Management"
  , "Second Unit Director or Assistant Director"
  , "Second Unit or Assistant Director"
  , "Art Department"
  , "Sound Department"
  , "Special Effects"
  , "Visual Effects"
  , "Stunts"
  , "Camera and Electrical Department"
  , "Animation Department"
  , "Casting Department"
  , "Costume and Wardrobe Department"
  , "Makeup Department"
  , "Make-Up Department"
  , "Editorial Department"
  , "Location Management"
  , "Music Department"
  , "Script and Continuity Department"
  , "Transportation Department"
  , "Color Department"
  , "Production Department"
  , "Additional Crew"
  , "Miscellaneous Crew"
  , "Soundtrack"
  , "Thanks"
  ]

-- Split a job line where IMDb glued two jobs together. A split happens
-- where a known job starts right after a letter, a digit or a closing
-- parenthesis, as in "lighting technicianrigging electrician". Only the
-- jobs after the first need to be known; an unknown job followed by a
-- known one still splits. Two glued unknown jobs stay one job, and the
-- review screen shows it for the user to correct.
splitJobs :: Text -> [Text]
splitJobs line = filter (not . T.null) (map T.strip (cut 0 (gluePoints line)))
  where
    cut from = \case
      [] -> [T.drop from line]
      (p : ps) -> T.take (p - from) (T.drop from line) : cut p ps

gluePoints :: Text -> [Int]
gluePoints line =
  [ i
  | i <- [1 .. T.length line - 1]
  , glues (T.index line (i - 1))
  , let after = T.toLower (T.drop i line)
  , any (`T.isPrefixOf` after) knownJobs
  ]
  where
    glues c = isLetter c || isDigit c || c == ')'

-- Jobs as IMDb writes them, lower case. The list is used only to find where
-- glued jobs meet.
knownJobs :: [Text]
knownJobs =
  [ "lighting technician"
  , "set lighting technician"
  , "chief lighting technician"
  , "lighting console programmer"
  , "lighting programmer"
  , "lighting director"
  , "lighting designer"
  , "lighting supervisor"
  , "rigging electrician"
  , "rigging electric"
  , "rigging gaffer"
  , "rigging programmer"
  , "rigging grip"
  , "key rigging grip"
  , "best boy rigging electric"
  , "best boy electric"
  , "best boy grip"
  , "best boy"
  , "electrician"
  , "electric"
  , "shop electric"
  , "dimmer board operator"
  , "board operator"
  , "generator operator"
  , "genny operator"
  , "gaffer"
  , "key grip"
  , "dolly grip"
  , "crane grip"
  , "grip"
  , "digital loader"
  , "film loader"
  , "camera loader"
  , "digital imaging technician"
  , "data wrangler"
  , "camera operator"
  , "remote camera operator"
  , "steadicam operator"
  , "focus puller"
  , "first assistant camera"
  , "second assistant camera"
  , "assistant camera"
  , "camera trainee"
  , "video assist operator"
  , "still photographer"
  , "director of photography"
  , "cinematographer"
  , "co-cinematographer"
  , "additional cinematographer"
  , "colorist"
  , "digital colorist"
  , "assistant editor"
  , "editor"
  , "location manager"
  , "production assistant"
  , "executive producer"
  , "producer"
  , "crew member"
  ]

-- The role a job tags: the job without its note, lower case.
-- "rigging electric: Weymouth" and "lighting technician (uncredited)" give
-- "rigging electric" and "lighting technician".
roleOf :: Text -> Text
roleOf job = T.toLower (T.strip (fst (T.breakOn ":" (fst (T.breakOn " (" job)))))

-- The field mapping for one pasted credit.
--
--   source id     "<section> / <title>"; when two credits in one paste
--                 share that, " / <years>" is added, and " / <n>" when
--                 they still collide (sourceIds)
--   kind          Credit
--   title         the title line
--   url           none; copied text carries no links
--   dates         January of the first year until January of the last
--                 (D28); until present for an open span; undated without
--                 a year line
--   description   the jobs as IMDb writes them, joined by ", ", then the
--                 episode count and the production status in parentheses
--   tags          role:<job without its note> for each job,
--                 industry:<television | film | games | podcast> from the
--                 title type, film when there is none
mapPaste :: [PasteCredit] -> [RawRecord]
mapPaste credits = zipWith record (sourceIds credits) credits
  where
    record sourceId c =
      RawRecord
        { rawSourceId = sourceId
        , rawKind = Credit
        , rawFields =
            ImportedFields
              { importedTitle = creditTitle c
              , importedOrganisation = Nothing
              , importedLocation = Nothing
              , importedUrl = Nothing
              , importedDates = datesOf (creditYears c)
              , importedPriority = Nothing
              , importedDescription = describe c
              , importedBullets = []
              }
        , rawTags =
            List.nub [(Role, roleOf job) | job <- creditJobs c, not (T.null (roleOf job))]
              <> [(Industry, maybe "film" (\k -> Map.findWithDefault "film" (T.toLower k) titleTypes) (creditType c))]
        , rawJson =
            object
              [ "line" .= creditLine c
              , "section" .= creditSection c
              , "title" .= creditTitle c
              , "titleType" .= creditType c
              , "jobs" .= creditJobs c
              , "years" .= fmap yearsText (creditYears c)
              , "status" .= creditStatus c
              , "episodes" .= creditEpisodes c
              ]
        }

describe :: PasteCredit -> Text
describe c =
  T.intercalate ", " (creditJobs c)
    <> maybe "" (\n -> " (" <> T.pack (show n) <> (if n == 1 then " episode)" else " episodes)")) (creditEpisodes c)
    <> maybe "" (\s -> " (" <> T.toLower s <> ")") (creditStatus c)

datesOf :: Maybe Years -> DateRange
datesOf = \case
  Nothing -> Undated
  Just (OneYear y) -> Dated (YearMonth y 1) (Until (YearMonth y 1))
  Just (YearSpan y z) -> Dated (YearMonth y 1) (Until (YearMonth (max y z) 1))
  Just (FromYear y) -> Dated (YearMonth y 1) Present

yearsText :: Years -> Text
yearsText = \case
  OneYear y -> T.pack (show y)
  YearSpan y z -> T.pack (show y) <> "-" <> T.pack (show z)
  FromYear y -> T.pack (show y) <> "-"

-- Source ids that are unique within one paste and stable across pastes of
-- the same page. A credit that gains a year keeps its id unless its title
-- collides with another in the same section.
sourceIds :: [PasteCredit] -> [Text]
sourceIds credits = numbered (map withYears credits)
  where
    base c = creditSection c <> " / " <> creditTitle c
    baseCounts = Map.fromListWith (+) [(base c, 1 :: Int) | c <- credits]
    withYears c
      | Map.findWithDefault 0 (base c) baseCounts > 1 = base c <> " / " <> maybe "undated" yearsText (creditYears c)
      | otherwise = base c
    numbered ids =
      let counts = Map.fromListWith (+) [(i, 1 :: Int) | i <- ids]
          go _ [] = []
          go seen (i : is)
            | Map.findWithDefault 0 i counts > 1 =
                let n = Map.findWithDefault (0 :: Int) i seen + 1
                 in (i <> " / " <> T.pack (show n)) : go (Map.insert i n seen) is
            | otherwise = i : go seen is
       in go Map.empty ids

