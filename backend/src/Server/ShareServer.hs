module Server.ShareServer (
  shareApplication,
) where

import Control.Monad.IO.Class (liftIO)
import qualified Data.Text.Lazy.Encoding as LTE
import Network.HTTP.Types (methodGet, methodHead, status405)
import Network.Wai (Middleware, mapResponseHeaders, modifyResponse, requestMethod, responseLBS)
import Servant

import API.ShareRoutes
import API.MediaTypes (PdfBytes (..))
import DB.SnapshotRows (SnapshotRow (..))
import Render.Html (notFoundPage, sharePage)
import Render.Outline (outline)
import Server.Env
import qualified Service.Publishing as Publish

-- The share listener. It serves exactly the routes of ShareAPI, answers GET
-- and HEAD only, and sends headers that keep the page out of caches and
-- search indexes and stop it loading anything from anywhere.
shareApplication :: AppEnv -> Application
shareApplication env = readOnly (hardened (serve shareApi (shareServer env)))

shareServer :: AppEnv -> Server ShareAPI
shareServer env = page :<|> pdf
  where
    secret = envSecret env

    -- An invalid token and a revoked token give the same 404.
    missing = err404 {errBody = LTE.encodeUtf8 notFoundPage, errHeaders = [("Content-Type", "text/html; charset=utf-8")]}

    page token = do
      row <- liftIO (runApp env (Publish.sharedSnapshot secret token))
      case row of
        Nothing -> throwError missing
        Just found -> pure (sharePage (token <> "/pdf") (outline (snapshotRowDocument found)))

    pdf token = do
      bytes <- liftIO (runApp env (Publish.sharedPdf secret token))
      maybe (throwError missing) (pure . PdfBytes) bytes

readOnly :: Middleware
readOnly app request reply
  | requestMethod request `elem` [methodGet, methodHead] = app request reply
  | otherwise = reply (responseLBS status405 [("Allow", "GET, HEAD")] "")

hardened :: Middleware
hardened =
  modifyResponse . mapResponseHeaders $
    ( <>
        [ ("Cache-Control", "no-store")
        , ("X-Robots-Tag", "noindex, nofollow")
        , ("Referrer-Policy", "no-referrer")
        , ("X-Content-Type-Options", "nosniff")
        , ("X-Frame-Options", "DENY")
        , ("Content-Security-Policy", "default-src 'none'; style-src 'unsafe-inline'; frame-ancestors 'none'")
        ]
    )
