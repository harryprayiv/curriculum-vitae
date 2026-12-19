module Service.Error (
  ServiceError (..),
  orNotFound,
) where

import Data.Text (Text)

-- Why a request was not carried out.
--
--   NotFound  the thing named does not exist
--   Refused   a rule forbids it; the texts say which
--   Upstream  something outside this program failed (Typst, a source)
data ServiceError
  = NotFound Text
  | Refused [Text]
  | Upstream Text
  deriving stock (Eq, Show)

orNotFound :: Text -> Maybe a -> Either ServiceError a
orNotFound what = maybe (Left (NotFound what)) Right
