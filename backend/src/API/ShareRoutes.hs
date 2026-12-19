module API.ShareRoutes (
  ShareAPI,
  shareApi,
) where

import Data.Proxy (Proxy (..))
import Data.Text (Text)
import qualified Data.Text.Lazy as LT
import Servant.API

import API.MediaTypes

-- Everything the share listener serves. There are two routes, both GET,
-- both keyed by a share token. No editor route is part of this type, so no
-- editor operation can be reached through the share listener.
type ShareAPI =
  "s" :> Capture "token" Text :> Get '[HTML] LT.Text
    :<|> "s" :> Capture "token" Text :> "pdf" :> Get '[PDF] PdfBytes

shareApi :: Proxy ShareAPI
shareApi = Proxy
