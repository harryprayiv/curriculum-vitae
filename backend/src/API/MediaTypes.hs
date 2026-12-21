module API.MediaTypes (
  PDF,
  PdfBytes (..),
  HTML,
  File,
  FileBytes (..),
) where

import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as LBS
import Data.OpenApi (NamedSchema (..), OpenApiType (..), ToSchema (..), binarySchema, type_)
import qualified Data.Text.Lazy as LT
import qualified Data.Text.Lazy.Encoding as LTE
import Control.Lens ((&), (?~))
import Network.HTTP.Media ((//), (/:))
import Servant.API (Accept (..), MimeRender (..))

data PDF

instance Accept PDF where
  contentType _ = "application" // "pdf"

newtype PdfBytes = PdfBytes ByteString

instance MimeRender PDF PdfBytes where
  mimeRender _ (PdfBytes bytes) = LBS.fromStrict bytes

instance ToSchema PdfBytes where
  declareNamedSchema _ = pure (NamedSchema (Just "PdfBytes") (binarySchema & type_ ?~ OpenApiString))

data HTML

instance Accept HTML where
  contentType _ = "text" // "html" /: ("charset", "utf-8")

instance MimeRender HTML LT.Text where
  mimeRender _ = LTE.encodeUtf8

-- A file for the browser to save, whatever its format. The file name and
-- the instruction to save it travel in the Content-Disposition header.
data File

instance Accept File where
  contentType _ = "application" // "octet-stream"

newtype FileBytes = FileBytes ByteString

instance MimeRender File FileBytes where
  mimeRender _ (FileBytes bytes) = LBS.fromStrict bytes

instance ToSchema FileBytes where
  declareNamedSchema _ = pure (NamedSchema (Just "FileBytes") (binarySchema & type_ ?~ OpenApiString))
