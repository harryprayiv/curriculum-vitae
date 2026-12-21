module Types.Export (
  ExportFormat (..),
  exportFormats,
  formatExtension,
  OfficeFormat (..),
  Download (..),
) where

import Control.Lens ((&), (?~))
import Data.ByteString (ByteString)
import Data.OpenApi (OpenApiType (..), ToParamSchema (..), enum_, type_)
import Data.Aeson (toJSON)
import Data.Text (Text)
import Servant.API (FromHttpApiData (..), ToHttpApiData (..))

-- Every format a published document can be downloaded in (D59). The set
-- is closed: a format is a constructor here, a renderer, and a line in the
-- frontend's mirror.
data ExportFormat
  = ExportPdf
  | ExportHtml
  | ExportMarkdown
  | ExportText
  | ExportLatex
  | ExportJsonResume
  | ExportDocx
  | ExportOdt
  | ExportRtf
  deriving stock (Eq, Ord, Show, Enum, Bounded)

exportFormats :: [ExportFormat]
exportFormats = [minBound .. maxBound]

-- The file extension, which is also how the format is named in a URL.
formatExtension :: ExportFormat -> Text
formatExtension = \case
  ExportPdf -> "pdf"
  ExportHtml -> "html"
  ExportMarkdown -> "md"
  ExportText -> "txt"
  ExportLatex -> "tex"
  ExportJsonResume -> "json"
  ExportDocx -> "docx"
  ExportOdt -> "odt"
  ExportRtf -> "rtf"

instance FromHttpApiData ExportFormat where
  parseUrlPiece piece =
    case filter ((== piece) . formatExtension) exportFormats of
      (format : _) -> Right format
      [] -> Left ("Unknown export format: " <> piece)

instance ToHttpApiData ExportFormat where
  toUrlPiece = formatExtension

instance ToParamSchema ExportFormat where
  toParamSchema _ = mempty & type_ ?~ OpenApiString & enum_ ?~ map (toJSON . formatExtension) exportFormats

-- The formats made by converting the HTML export with pandoc.
data OfficeFormat
  = Docx
  | Odt
  | Rtf
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- A file for the browser to save.
data Download = Download
  { downloadName :: Text
  , downloadBytes :: ByteString
  }
  deriving stock (Eq, Show)
