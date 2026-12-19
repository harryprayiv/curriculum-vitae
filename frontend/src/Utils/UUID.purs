module Utils.UUID (newId) where

import Prelude

import Effect (Effect)
import Types.Core (Id(..))

foreign import genUUIDImpl :: Effect String

-- A fresh identifier. The client names new records; the backend refuses a
-- command whose id collides in a way the rules forbid.
newId :: forall a. Effect (Id a)
newId = Id <$> genUUIDImpl
