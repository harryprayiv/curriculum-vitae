module Domain.Token (
  Secret (..),
  signToken,
  verifyToken,
) where

import qualified Crypto.Hash.SHA256 as SHA256
import Data.Bits (xor, (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base64.URL as B64
import qualified Data.ByteString.Lazy as LBS
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.UUID as UUID

import Types.Id (Id (..))
import Types.Publish (ShareToken, Snapshot)

-- The server's signing key. Read from a file at startup; never logged and
-- never sent anywhere.
newtype Secret = Secret ByteString

-- HMAC-SHA256 over the token id followed by the snapshot id, keyed with the
-- secret. cryptohash-sha256 works on plain ByteStrings, so no byte-array
-- class from memory or ram is involved.
mac :: Secret -> Id ShareToken -> Id Snapshot -> ByteString
mac (Secret key) token snapshot = SHA256.hmac key (bytes token <> bytes snapshot)
  where
    bytes :: Id a -> ByteString
    bytes = LBS.toStrict . UUID.toByteString . unId

-- Equality that takes the same time wherever the first difference is, so
-- the time a rejection takes says nothing about how much of a forged
-- signature was right. The length is public: every signature is 32 bytes.
constantTimeEq :: ByteString -> ByteString -> Bool
constantTimeEq a b =
  BS.length a == BS.length b
    && foldr (.|.) 0 (BS.zipWith xor a b) == 0

-- The share token string: the token id, a dot, and the MAC in unpadded
-- URL-safe base64. The MAC ties the token to one snapshot, so a token row
-- moved to another snapshot stops verifying.
signToken :: Secret -> Id ShareToken -> Id Snapshot -> Text
signToken secret token snapshot =
  UUID.toText (unId token)
    <> "."
    <> TE.decodeUtf8 (B64.encodeUnpadded (mac secret token snapshot))

-- Split a presented string into the token id and the signature bytes. This
-- checks shape only. The caller looks the token row up by id and then calls
-- the returned check with the snapshot id from that row.
verifyToken :: Secret -> Text -> Maybe (Id ShareToken, Id Snapshot -> Bool)
verifyToken secret presented =
  case T.splitOn "." presented of
    [idPart, sigPart] -> do
      token <- Id <$> UUID.fromText idPart
      signature <- either (const Nothing) Just (B64.decodeUnpadded (TE.encodeUtf8 sigPart))
      pure (token, \snapshot -> constantTimeEq signature (mac secret token snapshot))
    _ -> Nothing
