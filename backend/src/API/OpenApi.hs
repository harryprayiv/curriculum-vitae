module API.OpenApi (
  editorOpenApi,
) where

import Control.Lens ((&), (.~), (?~))
import Data.OpenApi (OpenApi, description, info, title, version)
import Data.Proxy (Proxy (..))
import Servant.API ((:>))
import Servant.OpenApi (toOpenApi)

import API.EditorRoutes (EditorJson)

editorOpenApi :: OpenApi
editorOpenApi =
  toOpenApi (Proxy :: Proxy ("api" :> EditorJson))
    & info . title .~ "curriculum-vitae editor"
    & info . version .~ "0.1.0"
    & info . description ?~ "The editor API. It has no authentication and must only be reachable on the LAN."
