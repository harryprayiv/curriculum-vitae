module Domain.Token (
  Secret (..),
  signToken,
  verifyToken,
) where

import Crypto.Hash.Algorithms (SHA256)
import Crypto.MAC.HMAC (HMAC, hmac)
import qualified Data.ByteArray as BA
import Data.ByteString (ByteString)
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

mac :: Secret -> Id ShareToken -> Id Snapshot -> ByteString
mac (Secret key) token snapshot =
  BA.convert (hmac key (bytes token <> bytes snapshot) :: HMAC SHA256)
  where
    bytes :: Id a -> ByteString
    bytes = LBS.toStrict . UUID.toByteString . unId

-- The share token string: the token id, a dot, and an HMAC-SHA256 over the
-- token id and the snapshot id. The signature ties the token to one
-- snapshot, so a token row moved to another snapshot would stop verifying.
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
      pure (token, \snapshot -> BA.constEq signature (mac secret token snapshot))
    _ -> Nothing
