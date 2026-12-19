module API.Request
  ( ApiError(..)
  , describe
  , get
  , post
  , postEmpty
  ) where

import Prelude

import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Effect.Aff (Aff, attempt)
import Effect.Exception (message)
import Fetch (Method(..), fetch)
import Fetch.Yoga.Json (fromJSON)
import Foreign (Foreign)
import Yoga.JSON (class ReadForeign, class WriteForeign, writeJSON)

-- What can go wrong with one request.
--   Refused:     the server answered with a status outside 200 to 299. Carries
--                the status and the response body as text. The backend puts
--                the reasons for a refusal in the body, one per line.
--   Unreachable: fetch itself failed.
--   Undecodable: the server answered 2xx and the body did not decode.
data ApiError
  = Refused Int String
  | Unreachable String
  | Undecodable String

-- Text for showing to a person. A refusal shows the server's own message.
describe :: ApiError -> String
describe = case _ of
  Refused code "" -> "The server refused the request (HTTP " <> show code <> ")"
  Refused _ body -> body
  Unreachable msg -> "Could not reach the server: " <> msg
  Undecodable msg -> "The server's answer could not be read: " <> msg

-- The one place a request is sent. The frontend is served by the backend,
-- so every path is relative to the page's origin and no CORS is involved.
-- The status is checked before the body is decoded.
request
  :: forall a
   . Method
  -> String
  -> Maybe String
  -> (Aff Foreign -> Aff a)
  -> Aff (Either ApiError a)
request method path mBody decode = do
  sent <- attempt case mBody of
    Nothing ->
      fetch path { method, headers: { "Accept": "application/json" } }
    Just body ->
      fetch path
        { method
        , body
        , headers: { "Content-Type": "application/json", "Accept": "application/json" }
        }
  case sent of
    Left err -> pure (Left (Unreachable (message err)))
    Right response ->
      if response.status >= 200 && response.status < 300 then do
        decoded <- attempt (decode response.json)
        pure case decoded of
          Left err -> Left (Undecodable (message err))
          Right value -> Right value
      else do
        body <- attempt response.text
        pure case body of
          Left _ -> Left (Refused response.status "")
          Right text -> Left (Refused response.status text)

get :: forall a. ReadForeign a => String -> Aff (Either ApiError a)
get path = request GET path Nothing fromJSON

post :: forall req res. WriteForeign req => ReadForeign res => String -> req -> Aff (Either ApiError res)
post path body = request POST path (Just (writeJSON body)) fromJSON

postEmpty :: forall a. ReadForeign a => String -> Aff (Either ApiError a)
postEmpty path = request POST path Nothing fromJSON
