module Types.Id (
  Id (..),
  idText,
) where

import Data.Aeson (FromJSON (..), ToJSON (..))
import Data.Kind (Type)
import Data.OpenApi (ToParamSchema (..), ToSchema (..))
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Typeable (Typeable)
import Data.UUID (UUID)
import qualified Data.UUID as UUID
import Servant.API (FromHttpApiData (..))

-- An identifier for a record of type a. The type parameter is phantom: it
-- stops an entry id being passed where a tag id is expected. On the wire an
-- Id is the UUID as a string.
newtype Id (a :: Type) = Id {unId :: UUID}
  deriving stock (Eq, Ord, Show)

idText :: Id a -> Text
idText = UUID.toText . unId

instance ToJSON (Id a) where
  toJSON = toJSON . unId

instance FromJSON (Id a) where
  parseJSON = fmap Id . parseJSON

instance FromHttpApiData (Id a) where
  parseUrlPiece = fmap Id . parseUrlPiece

instance ToParamSchema (Id a) where
  toParamSchema _ = toParamSchema (Proxy :: Proxy UUID)

instance (Typeable a) => ToSchema (Id a) where
  declareNamedSchema _ = declareNamedSchema (Proxy :: Proxy UUID)
