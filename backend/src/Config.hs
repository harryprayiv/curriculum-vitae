module Config (
  Config (..),
  loadConfig,
) where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import System.Environment (lookupEnv)
import Text.Read (readMaybe)

-- Everything the process is told from outside, all through environment
-- variables. Secrets are named by file, never passed by value, so they do
-- not appear in the unit file or the process environment.
data Config = Config
  { configDatabase :: Text
  -- ^ CV_DATABASE_URL. A libpq connection string.
  , configEditorHost :: String
  -- ^ CV_EDITOR_HOST. The address the editor listens on.
  , configEditorPort :: Int
  -- ^ CV_EDITOR_PORT.
  , configShareHost :: String
  -- ^ CV_SHARE_HOST. The address the share listener listens on.
  , configSharePort :: Int
  -- ^ CV_SHARE_PORT.
  , configShareBase :: Text
  -- ^ CV_SHARE_BASE_URL. How the share listener is reached from outside,
  -- for building links. No trailing slash.
  , configSecretFile :: FilePath
  -- ^ CV_SECRET_FILE. The share token signing key.
  , configTypst :: FilePath
  -- ^ CV_TYPST_BIN.
  , configTemplateDir :: FilePath
  -- ^ CV_TEMPLATE_DIR. Holds templates.json and one directory per template.
  , configStaticDir :: FilePath
  -- ^ CV_STATIC_DIR. The built frontend.
  , configGithubTokenFile :: Maybe FilePath
  -- ^ CV_GITHUB_TOKEN_FILE. Optional.
  , configTmdbKeyFile :: Maybe FilePath
  -- ^ CV_TMDB_KEY_FILE. Optional.
  , configCalendarUrlFile :: Maybe FilePath
  -- ^ CV_WORK_CALENDAR_URL_FILE. Optional. A file holding the published
  -- link of the work calendar.
  , configFontDir :: Maybe FilePath
  -- ^ CV_FONT_DIR. Optional. A directory of font files for Typst, beside
  -- the fonts built into it. Without it the templates fall back to
  -- Libertinus Serif.
  , configPandoc :: FilePath
  -- ^ CV_PANDOC_BIN. Makes the docx, odt and rtf exports.
  , configGeocoder :: Maybe Text
  -- ^ CV_GEOCODER_URL. Unset by default. When set, the place search asks
  -- this Photon server over HTTP in place of the local gazetteer. No
  -- trailing slash.
  , configGazetteerDir :: Maybe FilePath
  -- ^ CV_GAZETTEER_DIR. A directory holding cities.tsv, countries.tsv and
  -- regions.tsv. The place search answers from it with no request to
  -- anywhere.
  }

loadConfig :: IO Config
loadConfig = do
  let text name fallback = maybe fallback id <$> lookupEnv name
      number name fallback = (\v -> fromMaybe fallback (v >>= readMaybe)) <$> lookupEnv name
  Config
    <$> (T.pack <$> text "CV_DATABASE_URL" "host=/run/postgresql dbname=curriculum_vitae")
    <*> text "CV_EDITOR_HOST" "127.0.0.1"
    <*> number "CV_EDITOR_PORT" 8080
    <*> text "CV_SHARE_HOST" "127.0.0.1"
    <*> number "CV_SHARE_PORT" 8081
    <*> (T.dropWhileEnd (== '/') . T.pack <$> text "CV_SHARE_BASE_URL" "http://localhost:8081")
    <*> text "CV_SECRET_FILE" "share-secret"
    <*> text "CV_TYPST_BIN" "typst"
    <*> text "CV_TEMPLATE_DIR" "templates"
    <*> text "CV_STATIC_DIR" "static"
    <*> lookupEnv "CV_GITHUB_TOKEN_FILE"
    <*> lookupEnv "CV_TMDB_KEY_FILE"
    <*> lookupEnv "CV_WORK_CALENDAR_URL_FILE"
    <*> lookupEnv "CV_FONT_DIR"
    <*> text "CV_PANDOC_BIN" "pandoc"
    <*> (geocoder . T.pack <$> text "CV_GEOCODER_URL" "")
    <*> lookupEnv "CV_GAZETTEER_DIR"
  where
    geocoder value
      | T.toLower (T.strip value) `elem` ["off", "none", ""] = Nothing
      | otherwise = Just (T.dropWhileEnd (== '/') (T.strip value))
