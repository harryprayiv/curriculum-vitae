module Types.Json (
  RawJson (..),
) where

import Data.Aeson (FromJSON, ToJSON, Value)
import Data.OpenApi (NamedSchema (..), ToSchema (..))

-- JSON that is stored and passed on without being interpreted: a source
-- record as the adapter received it, or an event payload shown in history.
newtype RawJson = RawJson Value
  deriving stock (Eq, Show)
  deriving newtype (ToJSON, FromJSON)

instance ToSchema RawJson where
  declareNamedSchema _ = pure (NamedSchema (Just "RawJson") mempty)
