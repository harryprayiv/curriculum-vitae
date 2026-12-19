module Types.Wire
  ( tagOf
  , contents
  , tagged
  , taggedWith
  , taggedRecord
  , readEnum
  , unknownTag
  ) where

import Prelude

import Control.Monad.Except (throwError)
import Data.Array (find)
import Data.List.NonEmpty (singleton)
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple, fst, snd)
import Foreign (F, Foreign, ForeignError(..), unsafeFromForeign, unsafeToForeign)
import Foreign.Index (readProp)
import Foreign.Object (Object)
import Foreign.Object as Object
import Yoga.JSON (class ReadForeign, class WriteForeign, readImpl, writeImpl)

-- Helpers for writing by hand the JSON that the backend's generic Aeson
-- instances produce. The shapes, checked on the backend by Test.WireSpec:
--
--   a record                         an object with the record's fields
--   a type of only bare constructors the constructor name as a string
--   a constructor with no fields     {"tag": "Name"}
--   a constructor with one field     {"tag": "Name", "contents": value}
--   a constructor with named fields  {"tag": "Name", field: value, ...}
--   Maybe                            null or the value; a missing field
--                                    reads as Nothing

tagOf :: Foreign -> F String
tagOf f = readProp "tag" f >>= readImpl

contents :: forall a. ReadForeign a => Foreign -> F a
contents f = readProp "contents" f >>= readImpl

tagged :: String -> Foreign
tagged name = writeImpl { tag: name }

taggedWith :: forall a. WriteForeign a => String -> a -> Foreign
taggedWith name value = writeImpl { tag: name, contents: value }

-- A constructor with named fields: the record's own object with a tag
-- added beside its fields.
taggedRecord :: forall r. WriteForeign (Record r) => String -> Record r -> Foreign
taggedRecord name record =
  unsafeToForeign (Object.insert "tag" (writeImpl name) fields)
  where
  fields :: Object Foreign
  fields = unsafeFromForeign (writeImpl record)

readEnum :: forall a. String -> Array (Tuple String a) -> Foreign -> F a
readEnum what table f = do
  name <- readImpl f
  case find (\entry -> fst entry == name) table of
    Just entry -> pure (snd entry)
    Nothing -> throwError (singleton (ForeignError ("Unknown " <> what <> ": " <> name)))

unknownTag :: forall a. String -> String -> F a
unknownTag what name =
  throwError (singleton (ForeignError ("Unknown " <> what <> " constructor: " <> name)))
