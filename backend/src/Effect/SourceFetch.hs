module Effect.SourceFetch (
  SourceFetch (..),
  fetchRecords,
  SourceSecrets (..),
  runSourceFetchIO,
  runSourceFetchPure,
) where

import Control.Exception (SomeException, try)
import Data.Text (Text)
import qualified Data.Text as T
import Effectful
import Effectful.Dispatch.Dynamic
import Network.HTTP.Client (Manager)

import qualified Adapter.GitHub as GitHub
import qualified Adapter.Imdb as Imdb
import qualified Adapter.ImdbPaste as ImdbPaste
import qualified Adapter.Tmdb as Tmdb
import Types.Import (RawRecord, SourceSpec (..))

-- Fetch and map the records of one source. This is the only effect that
-- talks to the outside world on the user's behalf.
data SourceFetch :: Effect where
  FetchRecords :: SourceSpec -> SourceFetch m (Either Text [RawRecord])

type instance DispatchOf SourceFetch = Dynamic

fetchRecords :: (SourceFetch :> es) => SourceSpec -> Eff es (Either Text [RawRecord])
fetchRecords = send . FetchRecords

-- Credentials for the adapters, read from files at startup. Both are
-- optional: GitHub works without a token at a lower rate limit, and the
-- TMDb adapter refuses to run without a key.
data SourceSecrets = SourceSecrets
  { githubToken :: Maybe Text
  , tmdbKey :: Maybe Text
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

runSourceFetchPure :: [RawRecord] -> Eff (SourceFetch : es) a -> Eff es a
runSourceFetchPure records = interpret $ \_ -> \case
  FetchRecords _ -> pure (Right records)
