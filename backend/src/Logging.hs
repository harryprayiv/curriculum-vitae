module Logging (
  Log,
  newLog,
  closeLog,
  logInfo,
  logError,
  requestLogger,
) where

import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Katip
import Network.HTTP.Types (statusCode)
import Network.Wai (Middleware, rawPathInfo, requestMethod, responseStatus)
import System.IO (stdout)

newtype Log = Log LogEnv

newLog :: IO Log
newLog = do
  scribe <- mkHandleScribe ColorIfTerminal stdout (permitItem InfoS) V2
  env <- initLogEnv "curriculum-vitae" "production"
  Log <$> registerScribe "stdout" scribe defaultScribeSettings env

closeLog :: Log -> IO ()
closeLog (Log env) = () <$ closeScribes env

logAt :: Severity -> Log -> Namespace -> Text -> IO ()
logAt severity (Log env) namespace message =
  runKatipT env (logMsg namespace severity (logStr message))

logInfo :: Log -> Namespace -> Text -> IO ()
logInfo = logAt InfoS

logError :: Log -> Namespace -> Text -> IO ()
logError = logAt ErrorS

-- One line per request: method, path and status. The path of a share
-- request contains the token, so the share listener passes redact = True
-- and only the status is logged for it.
requestLogger :: Log -> Namespace -> Bool -> Middleware
requestLogger logger namespace redact app request respond =
  app request $ \response -> do
    let path = if redact then "(share)" else TE.decodeUtf8Lenient (rawPathInfo request)
        code = statusCode (responseStatus response)
    logInfo
      logger
      namespace
      (TE.decodeUtf8Lenient (requestMethod request) <> " " <> path <> " " <> T.pack (show code))
    respond response
