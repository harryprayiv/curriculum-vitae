module API.EditorRoutes (
  EditorJson,
  EditorAPI,
  editorApi,
  editorJson,
) where

import Data.OpenApi (OpenApi)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.UUID (UUID)
import Servant.API

import API.MediaTypes
import Types.Api
import Types.Compose
import Types.Events
import Types.Export (ExportFormat)
import Types.Id (Id)
import Types.Import
import Types.Place (Place)
import Types.Publish
import Types.Why
import Types.Work

-- Every JSON route of the editor. The OpenAPI document is generated from
-- this type, so it cannot fall out of step with the routes.
type EditorJson =
  "library" :> Get '[JSON] LibraryView
    :<|> "commands" :> ReqBody '[JSON] [DomainEvent] :> Post '[JSON] CommandResult
    :<|> "history" :> Capture "aggregate" UUID :> Get '[JSON] [EventRecord]
    :<|> "resolve" :> ReqBody '[JSON] Draft :> Post '[JSON] ResolvedDocument
    :<|> "pages" :> ReqBody '[JSON] Draft :> Post '[JSON] PageCount
    :<|> "why" :> "lists" :> ReqBody '[JSON] Draft :> Post '[JSON] [ListSummary]
    :<|> "why" :> "list" :> ReqBody '[JSON] WhyList :> Post '[JSON] ListWhy
    :<|> "why" :> "item" :> ReqBody '[JSON] WhyItem :> Post '[JSON] ItemWhy
    :<|> "coverage" :> Get '[JSON] CoverageReport
    :<|> "lint" :> Get '[JSON] [LintWarning]
    :<|> "snapshots" :> ReqBody '[JSON] Draft :> Post '[JSON] Snapshot
    :<|> "snapshots" :> Get '[JSON] [SnapshotSummary]
    :<|> "snapshots" :> Capture "snapshot" (Id Snapshot) :> Get '[JSON] Snapshot
    :<|> "snapshots" :> Capture "snapshot" (Id Snapshot) :> "pdf" :> Get '[PDF] PdfBytes
    :<|> "snapshots" :> Capture "snapshot" (Id Snapshot) :> "export" :> Capture "format" ExportFormat :> Get '[File] (Headers '[Header "Content-Disposition" Text] FileBytes)
    :<|> "snapshots" :> Capture "snapshot" (Id Snapshot) :> "tokens" :> Post '[JSON] ShareToken
    :<|> "tokens" :> Capture "token" (Id ShareToken) :> "revoke" :> Post '[JSON] ShareToken
    :<|> "applications" :> Get '[JSON] [Application]
    :<|> "applications" :> ReqBody '[JSON] NewApplication :> Post '[JSON] Application
    :<|> "applications" :> Capture "application" (Id Application) :> "attachment" :> ReqBody '[JSON] Attachment :> Post '[JSON] Application
    :<|> "applications" :> Capture "application" (Id Application) :> "notes" :> ReqBody '[JSON] NotesUpdate :> Post '[JSON] Application
    :<|> "applications" :> Capture "application" (Id Application) :> "transition" :> ReqBody '[JSON] ApplicationCommand :> Post '[JSON] Application
    :<|> "imports" :> ReqBody '[JSON] SourceSpec :> Post '[JSON] ImportRun
    :<|> "imports" :> "candidates" :> Get '[JSON] [Candidate]
    :<|> "imports" :> "candidates" :> Capture "candidate" (Id Candidate) :> "decision" :> ReqBody '[JSON] Decision :> Post '[JSON] Candidate
    :<|> "workdays" :> Get '[JSON] WorkLogView
    :<|> "workdays" :> "calendar" :> ReqBody '[JSON] CalendarUpload :> Post '[JSON] CalendarResult
    :<|> "workdays" :> "calendar" :> "sync" :> Post '[JSON] CalendarResult
    :<|> "places" :> QueryParam' '[Required, Strict] "q" Text :> Get '[JSON] [Place]
    :<|> "places" :> "suggestions" :> Get '[JSON] [LocationSuggestion]

-- The editor listener: the JSON routes, the live event stream, the OpenAPI
-- document, and the frontend's static files for everything else.
type EditorAPI =
  "api" :> EditorJson
    :<|> "api" :> "events" :> Raw
    :<|> "openapi.json" :> Get '[JSON] OpenApi
    :<|> Raw

editorApi :: Proxy EditorAPI
editorApi = Proxy

editorJson :: Proxy EditorJson
editorJson = Proxy
