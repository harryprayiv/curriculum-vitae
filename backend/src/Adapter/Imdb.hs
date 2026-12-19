module Adapter.Imdb (
  fetch,
  Principal (..),
  Basics (..),
  parsePrincipal,
  parseBasics,
  mapCredit,
) where

import qualified Codec.Compression.GZip as GZip
import Data.Aeson (object, (.=))
import qualified Data.ByteString.Lazy as LBS
import qualified Data.ByteString.Lazy.Char8 as LBC
import qualified Data.List as List
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Text.Read (readMaybe)

import Types.Core
import Types.Import

data Principal = Principal
  { principalTitle :: Text
  , principalCategory :: Text
  , principalJob :: Maybe Text
  }
  deriving stock (Eq, Show)

data Basics = Basics
  { basicsTitle :: Text
  , basicsType :: Text
  , basicsName :: Text
  , basicsStart :: Maybe Int
  , basicsEnd :: Maybe Int
  }
  deriving stock (Eq, Show)

-- Read one person's credits from the IMDb non-commercial datasets, given as
-- files on this machine: title.principals.tsv and title.basics.tsv, plain
-- or gzipped. Nothing is fetched from IMDb. The files are read as streams
-- in two passes: the first keeps the person's rows of title.principals, the
-- second keeps the title.basics rows those name.
fetch :: Text -> FilePath -> FilePath -> IO (Either Text [RawRecord])
fetch name principalsPath basicsPath = do
  principals <- mapMaybe (parsePrincipal name) <$> rows principalsPath
  -- Forced before the second file is opened, so the first can be closed.
  let wanted = Map.fromListWith (<>) [(principalTitle p, [p]) | p <- principals]
  basics <- Map.size wanted `seq` (mapMaybe parseBasics <$> rows basicsPath)
  pure . Right $
    [ mapCredit b p
    | b <- filter ((`Map.member` wanted) . basicsTitle) basics
    , p <- Map.findWithDefault [] (basicsTitle b) wanted
    ]
  where
    rows path = do
      bytes <- LBS.readFile path
      pure (map lineText (LBC.lines (if ".gz" `List.isSuffixOf` path then GZip.decompress bytes else bytes)))
    lineText = T.splitOn "\t" . TE.decodeUtf8Lenient . LBS.toStrict

-- title.principals columns: tconst ordering nconst category job characters.
parsePrincipal :: Text -> [Text] -> Maybe Principal
parsePrincipal name = \case
  (title : _ : person : category : job : _)
    | person == name -> Just (Principal title category (present job))
  _ -> Nothing

-- title.basics columns: tconst titleType primaryTitle originalTitle isAdult
-- startYear endYear runtimeMinutes genres.
parseBasics :: [Text] -> Maybe Basics
parseBasics = \case
  (title : kind : name : _ : _ : start : end : _)
    | "tt" `T.isPrefixOf` title -> Just (Basics title kind name (year start) (year end))
  _ -> Nothing
  where
    year t = present t >>= readMaybe . T.unpack

present :: Text -> Maybe Text
present t = if t == "\\N" || T.null t then Nothing else Just t

-- The field mapping for one credit.
--
--   source id     <tconst>:<category>
--   kind          Credit
--   title         primaryTitle
--   url           the IMDb page of the title
--   dates         startYear until endYear, or until startYear when there
--                 is no endYear, as year-only dates (D44); undated when the
--                 dataset has no startYear. The datasets carry years only.
--   description   job when present, otherwise the category
--   tags          role:<category>, industry:television for series and
--                 episodes, industry:film otherwise
mapCredit :: Basics -> Principal -> RawRecord
mapCredit b p =
  RawRecord
    { rawSourceId = basicsTitle b <> ":" <> principalCategory p
    , rawKind = Credit
    , rawFields =
        ImportedFields
          { importedTitle = basicsName b
          , importedOrganisation = Nothing
          , importedLocation = Nothing
          , importedUrl = Just ("https://www.imdb.com/title/" <> basicsTitle b <> "/")
          , importedDates = case basicsStart b of
              Nothing -> Undated
              Just start ->
                Dated (yearOnly start) (Until (yearOnly (max start (maybe start id (basicsEnd b)))))
          , importedPriority = Nothing
          , importedDescription = maybe category id (principalJob p)
          , importedBullets = []
          }
    , rawTags =
        [ (Role, category)
        , (Industry, if "tv" `T.isPrefixOf` basicsType b && basicsType b /= "tvMovie" then "television" else "film")
        ]
    , rawJson =
        object
          [ "tconst" .= basicsTitle b
          , "titleType" .= basicsType b
          , "primaryTitle" .= basicsName b
          , "startYear" .= basicsStart b
          , "endYear" .= basicsEnd b
          , "category" .= principalCategory p
          , "job" .= principalJob p
          ]
    }
  where
    category = T.replace "_" " " (principalCategory p)
