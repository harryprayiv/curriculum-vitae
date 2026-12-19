module Store
  ( Store
  , Notice(..)
  , newStore
  , ask
  , loaded
  ) where

import Prelude

import API.Editor as Api
import API.Request (ApiError)
import API.Request as Request
import Data.Either (Either(..))
import Data.Filterable (filterMap)
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Aff (Aff, launchAff_)
import Effect.Class (liftEffect)
import FRP.Poll (Poll)
import Types.Api (LibraryView)
import Types.Events (Command)
import Types.RemoteData (RemoteData(..))
import Utils.Hot (newHot)

data Notice
  = Quiet
  | Good String
  | Bad String

-- What every page is given.
--
--   library  the library as the backend last sent it
--   now      the same, read at this moment
--   refresh  read the library again
--   send     propose a batch of commands. Accepted: the library is read
--            again and the continuation runs. Refused: the backend's
--            reasons are shown and nothing else happens.
--   notice   the message bar
--
-- The frontend never changes the library itself. It holds what the backend
-- sent and asks again.
type Store =
  { library :: Poll (RemoteData LibraryView)
  , now :: Effect (RemoteData LibraryView)
  , refresh :: Effect Unit
  , send :: Array Command -> Effect Unit -> Effect Unit
  , notice :: Poll Notice
  , say :: Notice -> Effect Unit
  }

newStore :: Effect Store
newStore = do
  library <- newHot Loading
  notice <- newHot Quiet
  let
    refresh = launchAff_ do
      result <- Api.library
      liftEffect $ library.push case result of
        Left err -> Failure (Request.describe err)
        Right view -> Success view

    send commands done = launchAff_ do
      result <- Api.commands commands
      liftEffect case result of
        Left err -> notice.push (Bad (Request.describe err))
        Right _ -> do
          notice.push (Good "Saved.")
          refresh
          done
  pure
    { library: library.poll
    , now: library.read
    , refresh
    , send
    , notice: notice.poll
    , say: notice.push
    }

-- Run a request that is not a library command and report a failure in the
-- message bar.
ask :: forall a. Store -> Aff (Either ApiError a) -> (a -> Effect Unit) -> Effect Unit
ask store request done = launchAff_ do
  result <- request
  liftEffect case result of
    Left err -> store.say (Bad (Request.describe err))
    Right value -> done value

-- The library once it has arrived, and each later version of it.
loaded :: Store -> Poll LibraryView
loaded store = filterMap pick store.library
  where
  pick = case _ of
    Success view -> Just view
    _ -> Nothing
