module Effect.SourceFetch (
  SourceFetch (..),
  fetchRecords,
  fetchCalendar,
  calendarConfigured,
  SourceSecrets (..),
  runSourceFetchIO,
  runSourceFetchPure,
) where

import Control.Exception (SomeException, try)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import Effectful
import Effectful.Dispatch.Dynamic
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Text.Encoding as TE
import Network.HTTP.Client (Manager, httpLbs, parseRequest, responseBody, responseStatus)
import Network.HTTP.Types (statusCode)

import qualified Adapter.GitHub as GitHub
import qualified Adapter.Imdb as Imdb
import qualified Adapter.ImdbPaste as ImdbPaste
import qualified Adapter.Tmdb as Tmdb
import Types.Import (RawRecord, SourceSpec (..))

-- Fetch and map the records of one source, and fetch the user's work
-- calendar from its published link. This is the only effect that talks to
-- the outside world on the user's behalf.
data SourceFetch :: Effect where
  FetchRecords :: SourceSpec -> SourceFetch m (Either Text [RawRecord])
  FetchCalendar :: SourceFetch m (Either Text Text)
  CalendarConfigured :: SourceFetch m Bool

type instance DispatchOf SourceFetch = Dynamic

fetchRecords :: (SourceFetch :> es) => SourceSpec -> Eff es (Either Text [RawRecord])
fetchRecords = send . FetchRecords

fetchCalendar :: (SourceFetch :> es) => Eff es (Either Text Text)
fetchCalendar = send FetchCalendar

calendarConfigured :: (SourceFetch :> es) => Eff es Bool
calendarConfigured = send CalendarConfigured

-- Credentials for the adapters, read from files at startup. All are
-- optional: GitHub works without a token at a lower rate limit, the TMDb
-- adapter refuses to run without a key, and calendar sync is offered only
-- when the calendar's published link is configured. The link is a secret:
-- anyone who has it can read the calendar.
data SourceSecrets = SourceSecrets
  { githubToken :: Maybe Text
  , tmdbKey :: Maybe Text
  , calendarUrl :: Maybe Text
  }

runSourceFetchIO :: (IOE :> es) => Manager -> SourceSecrets -> Eff (SourceFetch : es) a -> Eff es a
runSourceFetchIO manager secrets = interpret $ \_ -> \case
  FetchRecords spec -> liftIO $ do
    outcome <- try $ case spec of
      GitHubSource user forks -> GitHub.fetch manager (githubToken secrets) user forks
      TmdbSource person -> case tmdbKey secrets of
        Nothing -> pure (Left "No TMDb API key is configured.")
        Just key -> Tmdb.fetch manager key person
      ImdbFilesSource name principals basics -> Imdb.fetch name (T.unpack principals) (T.unpack basics)
      ImdbPasteSource pasted -> pure (ImdbPaste.readPaste pasted)
    pure $ case outcome of
      Left (err :: SomeException) -> Left ("The source could not be read: " <> T.pack (show err))
      Right result -> result
  FetchCalendar -> liftIO $ case calendarUrl secrets of
    Nothing -> pure (Left "No calendar link is configured.")
    Just link -> do
      -- webcal:// is the same resource over https.
      let url = T.unpack (maybe link ("https://" <>) (T.stripPrefix "webcal://" link))
      outcome <- try $ do
        request <- parseRequest url
        response <- httpLbs request manager
        let code = statusCode (responseStatus response)
        pure $
          if code == 200
            then Right (TE.decodeUtf8Lenient (LBS.toStrict (responseBody response)))
            else Left ("The calendar server answered " <> T.pack (show code) <> ". If you shared the calendar again, its link changed; update the link file.")
      pure $ case outcome of
        -- The exception text can hold the link, which is a secret, so it
        -- is not shown.
        Left (_ :: SomeException) -> Left "The calendar could not be fetched. Check the link file and the network."
        Right result -> result
  CalendarConfigured -> pure (isJust (calendarUrl secrets))

runSourceFetchPure :: [RawRecord] -> Eff (SourceFetch : es) a -> Eff es a
runSourceFetchPure records = interpret $ \_ -> \case
  FetchRecords _ -> pure (Right records)
  FetchCalendar -> pure (Left "No calendar link is configured.")
  CalendarConfigured -> pure False
