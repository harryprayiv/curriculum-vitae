module API.Editor where

import Prelude

import API.Request (ApiError, get, post, postEmpty)
import Data.Either (Either)
import Data.Maybe (fromMaybe)
import JSURI (encodeURIComponent)
import Effect.Aff (Aff)
import Types.Api (CommandResult, CoverageReport, LibraryView, LocationSuggestion, PageCount)
import Types.Compose (Draft, LintWarning, ResolvedDocument)
import Types.Core (ApplicationT, CandidateT, Id, SnapshotT, TokenT, unId)
import Types.Events (Command, EventRecord)
import Types.Place (Place)
import Types.Import (Candidate, Decision, ImportRun, SourceSpec)
import Types.Publish (Application, ApplicationCommand, Attachment, NewApplication, NotesUpdate, ShareToken, Snapshot, SnapshotSummary)
import Types.Why (ItemWhy, ListSummary, ListWhy, WhyItem, WhyList)
import Types.Work (CalendarResult, CalendarUpload, WorkLogView)

-- One function per backend route. Paths match the backend's API.EditorRoutes.

library :: Aff (Either ApiError LibraryView)
library = get "/api/library"

-- A batch is accepted whole or refused whole.
commands :: Array Command -> Aff (Either ApiError CommandResult)
commands = post "/api/commands"

history :: String -> Aff (Either ApiError (Array EventRecord))
history aggregate = get ("/api/history/" <> aggregate)

resolve :: Draft -> Aff (Either ApiError ResolvedDocument)
resolve = post "/api/resolve"

-- How many pages the draft makes as a PDF in its template. The backend
-- typesets it to find out, so this is slower than resolve.
pages :: Draft -> Aff (Either ApiError PageCount)
pages = post "/api/pages"

-- Why an item is or is not in a document: the lists of the document, one
-- list seen from its own side, and one item through every list.
whyLists :: Draft -> Aff (Either ApiError (Array ListSummary))
whyLists = post "/api/why/lists"

whyList :: WhyList -> Aff (Either ApiError ListWhy)
whyList = post "/api/why/list"

whyItem :: WhyItem -> Aff (Either ApiError ItemWhy)
whyItem = post "/api/why/item"

coverage :: Aff (Either ApiError CoverageReport)
coverage = get "/api/coverage"

lint :: Aff (Either ApiError (Array LintWarning))
lint = get "/api/lint"

publish :: Draft -> Aff (Either ApiError Snapshot)
publish = post "/api/snapshots"

snapshots :: Aff (Either ApiError (Array SnapshotSummary))
snapshots = get "/api/snapshots"

pdfPath :: Id SnapshotT -> String
pdfPath snapshot = "/api/snapshots/" <> unId snapshot <> "/pdf"

issueToken :: Id SnapshotT -> Aff (Either ApiError ShareToken)
issueToken snapshot = postEmpty ("/api/snapshots/" <> unId snapshot <> "/tokens")

revokeToken :: Id TokenT -> Aff (Either ApiError ShareToken)
revokeToken token = postEmpty ("/api/tokens/" <> unId token <> "/revoke")

applications :: Aff (Either ApiError (Array Application))
applications = get "/api/applications"

createApplication :: NewApplication -> Aff (Either ApiError Application)
createApplication = post "/api/applications"

attach :: Id ApplicationT -> Attachment -> Aff (Either ApiError Application)
attach application = post ("/api/applications/" <> unId application <> "/attachment")

updateNotes :: Id ApplicationT -> NotesUpdate -> Aff (Either ApiError Application)
updateNotes application = post ("/api/applications/" <> unId application <> "/notes")

transition :: Id ApplicationT -> ApplicationCommand -> Aff (Either ApiError Application)
transition application = post ("/api/applications/" <> unId application <> "/transition")

runImport :: SourceSpec -> Aff (Either ApiError ImportRun)
runImport = post "/api/imports"

candidates :: Aff (Either ApiError (Array Candidate))
candidates = get "/api/imports/candidates"

decide :: Id CandidateT -> Decision -> Aff (Either ApiError Candidate)
decide candidate = post ("/api/imports/candidates/" <> unId candidate <> "/decision")

workLog :: Aff (Either ApiError WorkLogView)
workLog = get "/api/workdays"

importCalendar :: CalendarUpload -> Aff (Either ApiError CalendarResult)
importCalendar = post "/api/workdays/calendar"

-- Places matching what has been typed so far. The backend asks the
-- geocoder; the browser never does.
places :: String -> Aff (Either ApiError (Array Place))
places query = get ("/api/places?q=" <> fromMaybe "" (encodeURIComponent query))

-- The location texts of entries with no place, each with the places the
-- local gazetteer has for it.
locationSuggestions :: Aff (Either ApiError (Array LocationSuggestion))
locationSuggestions = get "/api/places/suggestions"

-- Where a snapshot downloads from in one export format. The format is its
-- file extension.
exportPath :: Id SnapshotT -> String -> String
exportPath snapshot extension = "/api/snapshots/" <> unId snapshot <> "/export/" <> extension

syncCalendar :: Aff (Either ApiError CalendarResult)
syncCalendar = postEmpty "/api/workdays/calendar/sync"
