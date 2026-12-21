module App (
  run,
  loadTemplates,
) where

import Control.Concurrent.Async (concurrently_)
import Control.Exception (bracket, throwIO)
import Control.Monad (mfilter)
import Data.Aeson (eitherDecodeFileStrict)
import qualified Data.ByteString as BS
import Data.String (fromString)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Network.HTTP.Client.TLS (newTlsManager)
import qualified Network.Wai.Handler.Warp as Warp
import System.Directory (doesFileExist)
import System.FilePath ((</>))

import Config
import DB.Pool (connect)
import DB.Schema (createTables)
import Domain.Token (Secret (..))
import Domain.Gazetteer (gazetteerSize)
import Effect.Geocode (PlaceSource (..), loadGazetteer, newGeocodeCache)
import Effect.LibraryStore (newLibraryCell)
import Effect.Pdf (TypstConfig (..))
import Effect.SourceFetch (SourceSecrets (..))
import Infrastructure.Broadcast (newBroadcaster)
import Logging
import Server.EditorServer (editorApplication)
import Server.Env
import Server.ShareServer (shareApplication)
import Types.Compose (Template (..))

-- Templates are data: templates.json in the template directory lists them.
-- Adding a template is adding a directory and a line there.
loadTemplates :: FilePath -> IO [Template]
loadTemplates dir = do
  decoded <- eitherDecodeFileStrict (dir </> "templates.json")
  templates <- either (\err -> throwIO (userError ("templates.json: " <> err))) pure decoded
  -- The specification requires at least one ATS-safe template.
  if any templateAtsSafe templates
    then pure templates
    else throwIO (userError "templates.json lists no ATS-safe template.")

-- Start both listeners. The editor and the share route are separate Warp
-- servers on separate ports, so the firewall can treat them differently
-- and neither can serve the other's routes.
run :: IO ()
run = bracket newLog closeLog $ \logger -> do
  config <- loadConfig
  secret <- BS.readFile (configSecretFile config)
  if BS.length secret < 32
    then throwIO (userError "CV_SECRET_FILE must hold at least 32 bytes.")
    else pure ()
  templates <- loadTemplates (configTemplateDir config)
  pool <- connect (configDatabase config) 4
  createTables pool
  cell <- newLibraryCell pool
  changes <- newBroadcaster 64
  manager <- newTlsManager
  github <- traverse readSecret (configGithubTokenFile config)
  tmdb <- traverse readSecret (configTmdbKeyFile config)
  calendar <- traverse readSecret (configCalendarUrlFile config)
  places <- newGeocodeCache
  -- Where places come from (D70): a Photon server only when the
  -- configuration names one, otherwise the local gazetteer, otherwise
  -- nowhere.
  placeSource <- case (configGeocoder config, configGazetteerDir config) of
    (Just url, _) -> do
      logInfo logger "startup" ("place search asks the Photon server at " <> url <> "; what is typed in a place box is sent there")
      pure (PhotonPlaces url)
    (Nothing, Just dir) -> do
      loaded <- loadGazetteer dir
      case loaded of
        Right gaz -> do
          logInfo logger "startup" ("place search is local: " <> T.pack (show (gazetteerSize gaz)) <> " places from " <> T.pack dir)
          pure (LocalPlaces gaz)
        Left reason -> do
          logError logger "startup" ("the gazetteer in " <> T.pack dir <> " could not be read, so place search is off: " <> reason)
          pure NoPlaces
    (Nothing, Nothing) -> do
      logInfo logger "startup" "place search is off: CV_GAZETTEER_DIR is not set"
      pure NoPlaces
  let env =
        AppEnv
          { envConfig = config
          , envPool = pool
          , envLibrary = cell
          , envChanges = changes
          , envSecret = Secret secret
          , envTypst = TypstConfig (configTypst config) (configTemplateDir config) templates (configFontDir config)
          , envHttp = manager
          , envSources = SourceSecrets github tmdb (mfilter (not . T.null) calendar)
          , envPlaces = places
          , envPlaceSource = placeSource
          , envLog = logger
          }
      settings host port = Warp.setHost (fromString host) (Warp.setPort port Warp.defaultSettings)
  -- The editor serves the built frontend. Say so at startup when it is
  -- missing, because the browser then shows nothing useful.
  frontendBuilt <- doesFileExist (configStaticDir config </> "index.html")
  if frontendBuilt
    then pure ()
    else
      logError logger "startup" $
        "No index.html in "
          <> T.pack (configStaticDir config)
          <> ". Build the frontend first (cv-frontend in the dev shell)."
  case configFontDir config of
    Just _ -> pure ()
    Nothing ->
      logError logger "startup" "CV_FONT_DIR is not set. Templates that ask for Inter or Source Serif 4 are set in Libertinus Serif instead."
  logInfo logger "startup" $
    "editor on "
      <> T.pack (configEditorHost config)
      <> ":"
      <> T.pack (show (configEditorPort config))
      <> ", share on "
      <> T.pack (configShareHost config)
      <> ":"
      <> T.pack (show (configSharePort config))
  concurrently_
    ( Warp.runSettings
        (settings (configEditorHost config) (configEditorPort config))
        (requestLogger logger "editor" False (editorApplication env))
    )
    ( Warp.runSettings
        (settings (configShareHost config) (configSharePort config))
        (requestLogger logger "share" True (shareApplication env))
    )
  where
    readSecret path = T.strip . TE.decodeUtf8 <$> BS.readFile path
