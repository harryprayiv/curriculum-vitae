module Adapter.Tmdb (
  fetch,
  mapCredits,
) where

import Data.Aeson (Value, eitherDecode, (.:), (.:?))
import qualified Data.Aeson as Aeson
import Data.Aeson.Types (Parser, parseEither)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Network.HTTP.Client (Manager, httpLbs, parseRequest, responseBody, responseStatus)
import Network.HTTP.Types (statusCode)
import Text.Read (readMaybe)

import Types.Core
import Types.Import

-- Read one person's film and television credits from the TMDb API.
fetch :: Manager -> Text -> Int -> IO (Either Text [RawRecord])
fetch manager key person = do
  request <-
    parseRequest
      ( "https://api.themoviedb.org/3/person/"
          <> show person
          <> "/combined_credits?api_key="
          <> T.unpack key
      )
  response <- httpLbs request manager
  let code = statusCode (responseStatus response)
  pure $
    if code == 200
      then either (Left . T.pack) mapCredits (eitherDecode (responseBody response))
      else Left ("TMDb answered " <> T.pack (show code))

-- The field mapping for the combined credits answer.
--
--   source id     credit_id
--   kind          Credit
--   title         title for a film, name for a series
--   url           the TMDb page of the film or series
--   dates         the month of release_date or first_air_date; undated
--                 when the title has no date yet
--   description   the job for a crew credit; "Cast: <character>" for a
--                 cast credit
--   tags          role:<job> or role:actor, industry:film or
--                 industry:television
mapCredits :: Value -> Either Text [RawRecord]
mapCredits = either (Left . T.pack) Right . parseEither parser
  where
    parser :: Value -> Parser [RawRecord]
    parser = Aeson.withObject "credits" $ \o -> do
      cast <- fromMaybe [] <$> o .:? "cast"
      crew <- fromMaybe [] <$> o .:? "crew"
      (<>) <$> mapM (credit True) crew <*> mapM (credit False) cast

    credit :: Bool -> Value -> Parser RawRecord
    credit isCrew value = flip (Aeson.withObject "credit") value $ \o -> do
      creditId <- o .: "credit_id"
      mediaId <- o .: "id" :: Parser Integer
      media <- fromMaybe "movie" <$> o .:? "media_type" :: Parser Text
      title <- maybe (o .: "name") pure =<< o .:? "title"
      released <- (>>= nonEmpty) <$> o .:? "release_date"
      aired <- (>>= nonEmpty) <$> o .:? "first_air_date"
      job <- (>>= nonEmpty) <$> o .:? "job"
      character <- (>>= nonEmpty) <$> o .:? "character"
      let dates = case (maybe aired Just released) >>= yearMonth of
            Just ym -> Dated ym (Until ym)
            Nothing -> Undated
          description
            | isCrew = fromMaybe "Crew" job
            | otherwise = maybe "Cast" ("Cast: " <>) character
      pure
        RawRecord
          { rawSourceId = creditId
          , rawKind = Credit
          , rawFields =
              ImportedFields
                { importedTitle = title
                , importedOrganisation = Nothing
                , importedLocation = Nothing
                , importedUrl = Just ("https://www.themoviedb.org/" <> media <> "/" <> T.pack (show mediaId))
                , importedDates = dates
                , importedPriority = Nothing
                , importedDescription = description
                , importedBullets = []
                }
          , rawTags =
              [ (Role, if isCrew then maybe "crew" T.toLower job else "actor")
              , (Industry, if media == "tv" then "television" else "film")
              ]
          , rawJson = value
          }

    nonEmpty t = if T.null (T.strip t) then Nothing else Just t

yearMonth :: Text -> Maybe YearMonth
yearMonth t = case T.splitOn "-" (T.take 7 t) of
  [y, m] -> YearMonth <$> readMaybe (T.unpack y) <*> readMaybe (T.unpack m)
  _ -> Nothing
