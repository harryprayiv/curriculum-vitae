module Adapter.GitHub (
  fetch,
  mapRepository,
  languageShares,
) where

import Data.Aeson (Value, eitherDecode, (.:), (.:?))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (Parser, parseEither)
import qualified Data.List as List
import Data.Maybe (fromMaybe)
import Data.Ord (Down (..), comparing)
import Data.Scientific (toBoundedInteger)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Network.HTTP.Client (Manager, httpLbs, parseRequest, requestHeaders, responseBody, responseStatus)
import Network.HTTP.Types (statusCode)
import Text.Read (readMaybe)

import Types.Core
import Types.Import

-- Read the repositories a user owns, with the language breakdown of each.
-- One request per page of 100 repositories and one per repository for its
-- languages. A token only raises the rate limit; nothing here needs one.
fetch :: Manager -> Maybe Text -> Text -> Bool -> IO (Either Text [RawRecord])
fetch manager token user includeForks = do
  repositories <- pages 1
  case repositories of
    Left err -> pure (Left err)
    Right repos -> do
      let wanted = filter (\r -> includeForks || not (isFork r)) repos
      records <- mapM withLanguages wanted
      pure (sequence records)
  where
    get :: String -> IO (Either Text Value)
    get url = do
      request <- parseRequest url
      response <-
        httpLbs
          request
            { requestHeaders =
                [ ("User-Agent", "curriculum-vitae")
                , ("Accept", "application/vnd.github+json")
                ]
                  <> [("Authorization", "Bearer " <> TE.encodeUtf8 t) | Just t <- [token]]
            }
          manager
      let code = statusCode (responseStatus response)
      pure $
        if code == 200
          then either (Left . T.pack) Right (eitherDecode (responseBody response))
          else Left ("GitHub answered " <> T.pack (show code) <> " for " <> T.pack url)

    pages :: Int -> IO (Either Text [Value])
    pages n = do
      page <- get ("https://api.github.com/users/" <> T.unpack user <> "/repos?type=owner&per_page=100&page=" <> show n)
      case page of
        Left err -> pure (Left err)
        Right (Aeson.Array items)
          | length items < 100 -> pure (Right (foldr (:) [] items))
          | otherwise -> fmap (foldr (:) [] items <>) <$> pages (n + 1)
        Right _ -> pure (Left "GitHub did not answer with a list of repositories.")

    isFork = \case
      Aeson.Object o -> KeyMap.lookup "fork" o == Just (Aeson.Bool True)
      _ -> False

    withLanguages repo = do
      languages <- case repo of
        Aeson.Object o | Just (Aeson.String url) <- KeyMap.lookup "languages_url" o -> get (T.unpack url)
        _ -> pure (Right (Aeson.object []))
      pure (languages >>= \l -> mapRepository repo (languageBytes l))

    languageBytes = \case
      Aeson.Object o ->
        [ (Key.toText k, n)
        | (k, Aeson.Number s) <- KeyMap.toList o
        , Just n <- [toBoundedInteger s]
        ]
      _ -> []

-- Each language's share of the repository in whole percent, largest first,
-- keeping those at ten percent or more.
languageShares :: [(Text, Int)] -> [(Text, Int)]
languageShares languages =
  [ (name, share)
  | (name, bytes) <- List.sortBy (comparing (Down . snd) <> comparing fst) languages
  , total > 0
  , let share = (bytes * 100) `div` total
  , share >= 10
  ]
  where
    total = sum (map snd languages)

-- The field mapping for one repository.
--
--   source id     the numeric repository id
--   kind          Project
--   title         name
--   organisation  none
--   location      none
--   url           html_url
--   dates         from the month of created_at until the month of pushed_at
--   priority      stargazers_count when it is above zero
--   description   description, or empty
--   bullets       one, "Written in A (70%), B (20%)", when languages are known
--   tags          lang:<language> for each language at ten percent or more,
--                 domain:<topic> for each topic
mapRepository :: Value -> [(Text, Int)] -> Either Text RawRecord
mapRepository repo languages = either (Left . T.pack) Right (parseEither parser repo)
  where
    shares = languageShares languages

    parser :: Value -> Parser RawRecord
    parser = Aeson.withObject "repository" $ \o -> do
      identifier <- o .: "id" :: Parser Integer
      name <- o .: "name"
      description <- o .:? "description"
      url <- o .:? "html_url"
      stars <- fromMaybe 0 <$> o .:? "stargazers_count" :: Parser Int
      created <- o .: "created_at"
      pushed <- o .:? "pushed_at"
      topics <- fromMaybe [] <$> o .:? "topics" :: Parser [Text]
      start <- maybe (fail "created_at is not a timestamp") pure (yearMonth created)
      let finish = max start (fromMaybe start (pushed >>= yearMonth))
      pure
        RawRecord
          { rawSourceId = T.pack (show identifier)
          , rawKind = Project
          , rawFields =
              ImportedFields
                { importedTitle = name
                , importedOrganisation = Nothing
                , importedLocation = Nothing
                , importedUrl = url
                , importedDates = Dated start (Until finish)
                , importedPriority = if stars > 0 then Just stars else Nothing
                , importedDescription = fromMaybe "" description
                , importedBullets =
                    [ "Written in "
                      <> T.intercalate ", " [n <> " (" <> T.pack (show s) <> "%)" | (n, s) <- shares]
                    | not (null shares)
                    ]
                }
          , rawTags =
              [(Lang, T.toLower n) | (n, _) <- shares]
                <> [(Domain, T.toLower t) | t <- topics]
          , rawJson = repo
          }

-- The year and month of an ISO 8601 timestamp such as 2021-03-04T05:06:07Z.
yearMonth :: Text -> Maybe YearMonth
yearMonth t = case T.splitOn "-" (T.take 7 t) of
  [y, m] -> YearMonth <$> readMaybe (T.unpack y) <*> readMaybe (T.unpack m)
  _ -> Nothing
