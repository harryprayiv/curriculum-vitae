module Adapter.GitHub (
  fetch,
  mapRepository,
  languageShares,
  describeFailure,
  enoughBudget,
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
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Network.HTTP.Client (Manager, httpLbs, parseRequest, requestHeaders, responseBody, responseHeaders, responseStatus)
import Network.HTTP.Types (statusCode)
import Text.Read (readMaybe)

import Types.Core
import Types.Import

-- What one request to the GitHub API gave back: the decoded body, and the
-- x-ratelimit-remaining header, the number of requests left in the current
-- window, when GitHub sent it.
data Reply = Reply Value (Maybe Int)

-- Why a request failed, in words for the user.
--
-- A 403 or 429 with no requests left is the rate limit: 60 requests an
-- hour without a token, 5000 with one. The message says when the window
-- resets and how to raise the limit. Any other failure carries the status
-- and GitHub's own message.
describeFailure :: Bool -> Int -> Maybe Int -> Maybe Integer -> Maybe Text -> String -> Text
describeFailure hasToken code remaining reset message url
  | code `elem` [403, 429] && remaining == Just 0 =
      "GitHub's rate limit is used up ("
        <> (if hasToken then "5000 requests an hour with a token" else "60 requests an hour without a token")
        <> ")."
        <> maybe "" (\t -> " It resets at " <> resetText t <> ".") reset
        <> (if hasToken then "" else " Set CV_GITHUB_TOKEN_FILE to a file holding a GitHub token to raise it.")
  | otherwise =
      "GitHub answered "
        <> T.pack (show code)
        <> " for "
        <> T.pack url
        <> maybe "" (": " <>) message
  where
    resetText t =
      T.pack (formatTime defaultTimeLocale "%H:%M UTC" (posixSecondsToUTCTime (fromInteger t)))

-- Whether the requests left cover the languages requests still to make.
-- Unknown is taken as enough: GitHub always sends the header, and a later
-- refusal is still reported.
enoughBudget :: Maybe Int -> Int -> Bool
enoughBudget budget needed = maybe True (>= needed) budget

-- Read the repositories a user owns, with the language breakdown of each.
-- One request per page of 100 repositories and one per repository for its
-- languages, so a user with 80 repositories needs 81 requests. Without a
-- token GitHub allows 60 an hour. After listing, the run checks that the
-- requests left cover the languages requests and stops before making any
-- if they do not. Any failure stops the run at once, so no request is
-- spent after one has been refused, and nothing is staged.
fetch :: Manager -> Maybe Text -> Text -> Bool -> IO (Either Text [RawRecord])
fetch manager token user includeForks = do
  listed <- pages 1
  case listed of
    Left err -> pure (Left err)
    Right (repos, budget) -> do
      let wanted = filter (\r -> includeForks || not (isFork r)) repos
      if enoughBudget budget (length wanted)
        then languagesFor wanted
        else
          pure . Left $
            "GitHub has "
              <> T.pack (maybe "?" show budget)
              <> " requests left in this hour and this import needs "
              <> T.pack (show (length wanted))
              <> " more, one per repository."
              <> if hasToken then "" else " Set CV_GITHUB_TOKEN_FILE to a file holding a GitHub token, which raises the limit to 5000 an hour."
  where
    hasToken = maybe False (not . T.null . T.strip) token

    get :: String -> IO (Either Text Reply)
    get url = do
      request <- parseRequest url
      response <-
        httpLbs
          request
            { requestHeaders =
                [ ("User-Agent", "curriculum-vitae")
                , ("Accept", "application/vnd.github+json")
                , ("X-GitHub-Api-Version", "2022-11-28")
                ]
                  <> [("Authorization", "Bearer " <> TE.encodeUtf8 (T.strip t)) | hasToken, Just t <- [token]]
            }
          manager
      let code = statusCode (responseStatus response)
          header name = TE.decodeUtf8Lenient <$> lookup name (responseHeaders response)
          remaining = header "x-ratelimit-remaining" >>= readMaybe . T.unpack
          reset = header "x-ratelimit-reset" >>= readMaybe . T.unpack
          message = case eitherDecode (responseBody response) of
            Right (Aeson.Object o) | Just (Aeson.String m) <- KeyMap.lookup "message" o -> Just m
            _ -> Nothing
      pure $
        if code == 200
          then either (Left . T.pack) (\v -> Right (Reply v remaining)) (eitherDecode (responseBody response))
          else Left (describeFailure hasToken code remaining reset message url)

    pages :: Int -> IO (Either Text ([Value], Maybe Int))
    pages n = do
      page <- get ("https://api.github.com/users/" <> T.unpack user <> "/repos?type=owner&per_page=100&page=" <> show n)
      case page of
        Left err -> pure (Left err)
        Right (Reply (Aeson.Array items) budget)
          | length items < 100 -> pure (Right (foldr (:) [] items, budget))
          | otherwise -> fmap (\(rest, later) -> (foldr (:) [] items <> rest, later)) <$> pages (n + 1)
        Right _ -> pure (Left "GitHub did not answer with a list of repositories.")

    -- One repository at a time, stopping at the first failure.
    languagesFor :: [Value] -> IO (Either Text [RawRecord])
    languagesFor = \case
      [] -> pure (Right [])
      repo : rest -> do
        record <- withLanguages repo
        case record of
          Left err -> pure (Left err)
          Right r -> fmap (r :) <$> languagesFor rest

    isFork = \case
      Aeson.Object o -> KeyMap.lookup "fork" o == Just (Aeson.Bool True)
      _ -> False

    withLanguages repo = do
      languages <- case repo of
        Aeson.Object o | Just (Aeson.String url) <- KeyMap.lookup "languages_url" o -> fmap (\(Reply body _) -> body) <$> get (T.unpack url)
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
