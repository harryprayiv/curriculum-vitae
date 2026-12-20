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
import API.MediaTypes (PdfBytes (..))
import Config (Config (..))
import Domain.Coverage (coverage)
import Domain.Decide (refusalText)
import Domain.Library
import Domain.Lint (lintLibrary)
import Domain.Resolve (resolve)
import Effect.ApplicationStore (listApplications)
import Effect.LibraryStore
import Effect.Pdf (TypstConfig (..))
import Effect.SnapshotStore (getSnapshotPdf)
import Infrastructure.SSE (sseStream)
import Server.Env
import qualified Service.TrackApplications as Applications
import Service.Error
import qualified Service.RunImports as Imports
import qualified Service.Publishing as Publish
import qualified Service.RecordWorkDays as WorkLog
import Types.Work (CalendarUpload (..))
import Types.Api
import Types.Compose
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
    :<|> ok (coverage . snd <$> readLibrary)
    :<|> ok (lintLibrary . snd <$> readLibrary)
    :<|> (\draft -> run env (Publish.publish secret draft))
    :<|> ok (Publish.listSnapshots secret)
    :<|> (\snapshot -> run env (Publish.getSnapshot secret snapshot))
    :<|> pdf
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
          }

    commands events = run env $ do
      outcome <- commit events
      pure $ case outcome of
        Left refusals -> Left (Refused (map refusalText refusals))
        Right position -> Right (CommandResult position)

    resolveDraft draft = run env $ do
      (position, lib) <- readLibrary
      pure (either (Left . NotFound) Right (resolve position lib draft))

    pdf snapshot = run env $ do
      bytes <- getSnapshotPdf snapshot
      pure (maybe (Left (NotFound "The snapshot does not exist.")) (Right . PdfBytes) bytes)
