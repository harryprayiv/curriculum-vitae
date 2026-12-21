module API.ShareRoutes (
  ShareAPI,
  shareApi,
) where

import Data.Proxy (Proxy (..))
import Data.Text (Text)
import qualified Data.Text.Lazy as LT
import Servant.API

import API.MediaTypes

-- Everything the share listener serves. Every route is a GET keyed by a
-- share token and answers with the one snapshot the token names: its
-- page, its PDF, and the same document as a Word file and as plain text
-- (D73). No editor route is part of this type, so no editor operation can
-- be reached through the share listener.
type ShareAPI =
  "s" :> Capture "token" Text :> Get '[HTML] LT.Text
    :<|> "s" :> Capture "token" Text :> "pdf" :> Get '[PDF] PdfBytes
    :<|> "s" :> Capture "token" Text :> "docx" :> Get '[File] (Headers '[Header "Content-Disposition" Text] FileBytes)
    :<|> "s" :> Capture "token" Text :> "txt" :> Get '[File] (Headers '[Header "Content-Disposition" Text] FileBytes)

shareApi :: Proxy ShareAPI
shareApi = Proxy
