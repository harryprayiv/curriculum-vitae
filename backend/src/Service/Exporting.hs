module Service.Exporting (
  export,
  exportRow,
  renderExport,
) where

import Data.Aeson.Encode.Pretty (Config (..), defConfig, encodePretty')
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Lazy.Encoding as LTE
import Effectful

import DB.SnapshotRows (SnapshotRow (..))
import Effect.Office
import Effect.SnapshotStore
import Render.Html (standalonePage)
import Render.JsonResume (jsonResume)
import Render.Latex (latex)
import Render.Markdown (markdown)
import Render.Outline (fileStem, outline)
import Render.PlainText (plainText)
import Service.Error
import Types.Compose (ResolvedDocument)
import Types.Export
import Types.Id (Id)
import Types.Publish (Snapshot)

-- A published document in one of the export formats (D59). Every format
-- is made from the snapshot's stored document, so every download of a
-- snapshot says the same thing as its PDF, whatever the library holds now.
-- The PDF is the one stored at publishing; it is never rendered again.
export ::
  (SnapshotStore :> es, Office :> es) =>
  Id Snapshot ->
  ExportFormat ->
  Eff es (Either ServiceError Download)
export snapshot format = do
  row <- getSnapshotRow snapshot
  case row of
    Nothing -> pure (Left (NotFound "The snapshot does not exist."))
    Just found -> exportRow found format

-- The same, for a snapshot already in hand. The share listener uses this
-- once a token has been checked.
exportRow ::
  (SnapshotStore :> es, Office :> es) =>
  SnapshotRow ->
  ExportFormat ->
  Eff es (Either ServiceError Download)
exportRow found format = do
  let document = snapshotRowDocument found
      name = fileStem (outline document) <> "." <> formatExtension format
  bytes <- case format of
    ExportPdf -> maybe (Left (NotFound "The snapshot has no PDF.")) Right <$> getSnapshotPdf (snapshotRowId found)
    _ -> renderExport format document
  pure (Download name <$> bytes)

-- Every format except PDF, from a resolved document. The text formats are
-- pure functions of the document. The office formats are the HTML export
-- converted by pandoc.
renderExport ::
  (Office :> es) =>
  ExportFormat ->
  ResolvedDocument ->
  Eff es (Either ServiceError ByteString)
renderExport format document = case format of
  ExportPdf -> pure (Left (Refused ["A PDF is made when a document is published, not on request."]))
  ExportHtml -> text (LBS.toStrict (LTE.encodeUtf8 html))
  ExportMarkdown -> text (TE.encodeUtf8 (markdown shape))
  ExportText -> text (TE.encodeUtf8 (plainText shape))
  ExportLatex -> text (TE.encodeUtf8 (latex shape))
  ExportJsonResume -> text (LBS.toStrict (encodePretty' sorted (jsonResume document)))
  ExportDocx -> office Docx
  ExportOdt -> office Odt
  ExportRtf -> office Rtf
  where
    shape = outline document
    html = standalonePage shape
    text = pure . Right
    office kind = either (Left . Upstream) Right <$> convertHtml kind html
    -- Keys in a fixed order, so the same document gives the same bytes.
    sorted = defConfig {confCompare = compare}
