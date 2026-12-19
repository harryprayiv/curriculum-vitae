module Infrastructure.SSE (
  sseStream,
) where

import Control.Concurrent.STM (atomically, readTChan)
import Data.Aeson (ToJSON, encode)
import qualified Data.ByteString.Builder as Builder
import Data.Int (Int64)
import Network.HTTP.Types (status200)
import Network.Wai (Application, StreamingBody, responseStream)

import Infrastructure.Broadcast (Broadcaster, Subscription (..), subscribe)

-- A server-sent event stream of everything published after the client
-- connected. Every event is flushed as it is sent. Without the flush Warp
-- holds frames in its output buffer and the client sees nothing until the
-- buffer fills.
sseStream :: forall a. (ToJSON a) => Broadcaster a -> Application
sseStream broadcaster _request respond = do
  sub <- subscribe broadcaster
  respond (responseStream status200 headers (body sub))
  where
    headers =
      [ ("Content-Type", "text/event-stream")
      , ("Cache-Control", "no-cache")
      , ("X-Accel-Buffering", "no")
      ]

    body :: Subscription a -> StreamingBody
    body sub write flush = do
      write (Builder.byteString ": connected\n\n")
      flush
      let loop = do
            (position, event) <- atomically (readTChan (subChan sub))
            send write position event
            flush
            loop
      loop

send :: (ToJSON a) => (Builder.Builder -> IO ()) -> Int64 -> a -> IO ()
send write position event =
  write $
    Builder.byteString "id: "
      <> Builder.string8 (show position)
      <> Builder.byteString "\ndata: "
      <> Builder.lazyByteString (encode event)
      <> Builder.byteString "\n\n"
