module Server.EditorServer (
  editorApplication,
) where

import Control.Monad.IO.Class (liftIO)
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Effectful (Eff)
import Network.Wai.Application.Static (defaultFileServerSettings)
import Servant
import WaiAppStatic.Types (StaticSettings (..))

import API.EditorRoutes
import API.OpenApi (editorOpenApi)
import API.MediaTypes (FileBytes (..), PdfBytes (..))
import Config (Config (..))
import Domain.Coverage (coverage)
import Domain.Explain (explainItem, explainList, explainLists)
import Domain.Decide (refusalText)
import Domain.Library
import Domain.Lint (lintLibrary)
import Domain.Resolve (resolve)
import Effect.ApplicationStore (listApplications)
import Effect.Geocode (PlaceSource (..), searchPlaces)
import Effect.LibraryStore
import Effect.Pdf (TypstConfig (..))
import Effect.SnapshotStore (getSnapshotPdf)
import Infrastructure.SSE (sseStream)
import Server.Env
import Service.ConvertLocations (locationSuggestions)
import qualified Service.Exporting as Export
import qualified Service.TrackApplications as Applications
import Service.Error
import qualified Service.RunImports as Imports
import qualified Service.Publishing as Publish
import qualified Service.RecordWorkDays as WorkLog
import Types.Why (WhyItem (..), WhyList (..))
import Types.Work (CalendarUpload (..))
import Types.Api
import Types.Compose
import Types.Export (Download (..))
import Types.Import (SourceLink (..))

editorApplication :: AppEnv -> Application
editorApplication env = serve editorApi (editorServer env)

editorServer :: AppEnv -> Server EditorAPI
editorServer env =
  jsonServer env
    :<|> Tagged (sseStream (envChanges env))
    :<|> pure editorOpenApi
    :<|> serveDirectoryWith staticSettings
  where
    -- The built frontend. Directory listings are off, so a missing or
    -- empty static directory gives 404 instead of a list of its files.
    staticSettings = (defaultFileServerSettings (configStaticDir (envConfig env))) {ssListing = Nothing}

-- Run a service and turn its refusal into an HTTP error whose body is the
-- reason in plain text, one per line. The frontend shows that text as is.
run :: AppEnv -> Eff AppEffects (Either ServiceError a) -> Handler a
run env action = do
  outcome <- liftIO (runApp env action)
  case outcome of
    Right value -> pure value
    Left (NotFound reason) -> throwError err404 {errBody = body [reason]}
    Left (Refused reasons) -> throwError err422 {errBody = body reasons}
    Left (Upstream reason) -> throwError err502 {errBody = body [reason]}
  where
    body = LBS.fromStrict . TE.encodeUtf8 . T.intercalate "\n"

jsonServer :: AppEnv -> Server EditorJson
jsonServer env =
  library
    :<|> commands
    :<|> (\aggregate -> ok (history aggregate))
    :<|> resolveDraft
    :<|> (\draft -> run env (Publish.countPages draft))
    :<|> (\draft -> explained (\lib -> explainLists lib draft))
    :<|> (\ask -> explained (\lib -> explainList lib (whyListDraft ask) (whyListAbout ask)))
    :<|> (\ask -> explained (\lib -> explainItem lib (whyItemDraft ask) (whyItemAbout ask)))
    :<|> ok (coverage . snd <$> readLibrary)
    :<|> ok (lintLibrary . snd <$> readLibrary)
    :<|> (\draft -> run env (Publish.publish secret draft))
    :<|> ok (Publish.listSnapshots secret)
    :<|> (\snapshot -> run env (Publish.getSnapshot secret snapshot))
    :<|> pdf
    :<|> download
    :<|> (\snapshot -> run env (Publish.issueToken secret snapshot))
    :<|> (\token -> run env (Publish.revokeToken secret token))
    :<|> ok listApplications
    :<|> (\new -> run env (Applications.create new))
    :<|> (\application attachment -> run env (Applications.attach application attachment))
    :<|> (\application notes -> run env (Applications.updateNotes application notes))
    :<|> (\application command -> run env (Applications.transition application command))
    :<|> (\spec -> run env (Imports.runImport spec))
    :<|> ok Imports.listCandidates
    :<|> (\candidate decision -> run env (Imports.decideCandidate candidate decision))
    :<|> ok WorkLog.workLog
    :<|> (\upload -> run env (WorkLog.importCalendar (calendarText upload)))
    :<|> run env WorkLog.syncCalendar
    :<|> (\query -> run env (either (Left . Upstream) Right <$> searchPlaces query))
    :<|> run env (Right <$> locationSuggestions)
  where
    secret = envSecret env

    ok :: Eff AppEffects a -> Handler a
    ok = run env . fmap Right

    library = ok $ do
      (position, lib) <- readLibrary
      pure
        LibraryView
          { viewPosition = position
          , viewIdentity = libIdentity lib
          , viewTags = Map.elems (libTags lib)
          , viewRegisters = Map.elems (libRegisters lib)
          , viewEntries = Map.elems (libEntries lib)
          , viewBullets = Map.elems (libBullets lib)
          , viewParagraphs = Map.elems (libParagraphs lib)
          , viewProfiles = Map.elems (libProfiles lib)
          , viewTargets = Map.elems (libTargets lib)
          , viewSelections =
              [ Selection p t [ItemMark item mark | (item, mark) <- Map.toList marks]
              | ((p, t), marks) <- Map.toList (libMarks lib)
              ]
          , viewLint = libLint lib
          , viewTemplates = typstTemplates (envTypst env)
          , viewLinks =
              [ LinkInfo (linkEntry l) (linkAdapter l) (linkSourceId l) (linkSyncedAt l)
              | l <- Map.elems (libLinks lib)
              ]
          , viewShareBase = configShareBase (envConfig env)
          , viewRolls = Map.elems (libRolls lib)
          , viewPeople = Map.elems (libPeople lib)
          , viewDayCounts = dayCounts lib
          , viewPlaceSearch = case envPlaceSource env of
              NoPlaces -> SearchOff
              LocalPlaces _ -> SearchLocal
              PhotonPlaces _ -> SearchRemote
          }

    commands events = run env $ do
      outcome <- commit events
      pure $ case outcome of
        Left refusals -> Left (Refused (map refusalText refusals))
        Right position -> Right (CommandResult position)

    explained :: (Library -> Either T.Text a) -> Handler a
    explained answer = run env $ do
      (_, lib) <- readLibrary
      pure (either (Left . NotFound) Right (answer lib))

    resolveDraft draft = run env $ do
      (position, lib) <- readLibrary
      pure (either (Left . NotFound) Right (resolve position lib draft))

    -- attachment makes the browser save the file under the given name.
    -- The name is ASCII letters, digits, hyphens and one dot, so it needs
    -- no quoting rules beyond the quotes themselves.
    download snapshot format = do
      file <- run env (Export.export snapshot format)
      pure
        ( addHeader
            ("attachment; filename=\"" <> downloadName file <> "\"")
            (FileBytes (downloadBytes file))
        )

    pdf snapshot = run env $ do
      bytes <- getSnapshotPdf snapshot
      pure (maybe (Left (NotFound "The snapshot does not exist.")) (Right . PdfBytes) bytes)
