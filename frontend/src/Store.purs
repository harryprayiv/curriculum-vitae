module Store
  ( Store
  , Choice
  , Notice(..)
  , newStore
  , ask
  , loaded
  ) where

import Prelude

import API.Editor as Api
import API.Request (ApiError)
import API.Request as Request
import Data.Array (elem, filter, find)
import Data.Either (Either(..), either)
import Data.Filterable (filterMap)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Effect (Effect)
import Effect.Exception (try)
import Effect.Aff (Aff, launchAff_)
import Effect.Class (liftEffect)
import FRP.Poll (Poll)
import Types.Api (LibraryView)
import Types.Compose (RenderOverride, emptyOverride)
import Types.Core (Id, ProfileT, TargetT)
import Types.Events (Command)
import Types.RemoteData (RemoteData(..))
import Utils.Hot (Hot, newHot)
import Web.HTML (window)
import Web.HTML.Window (localStorage)
import Web.Storage.Storage (getItem, setItem)
import Yoga.JSON (readJSON_, writeJSON)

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
  , choice :: Hot Choice
  }

-- The document being worked on: the Profile and Target chosen in the
-- composer, and the sections reordered or switched off there. It lives
-- here so that the composer and the Why page speak about the same
-- document, and so the choice is still there after visiting another page.
-- Nothing means no Profile or no Target is chosen yet.
type Choice =
  { profile :: Maybe (Id ProfileT)
  , target :: Maybe (Id TargetT)
  , override :: RenderOverride
  }

newStore :: Effect Store
newStore = do
  library <- newHot Loading
  notice <- newHot Quiet
  remembered <- recallChoice
  held <- newHot remembered
  let
    -- Every change of the choice is also written to the browser's storage,
    -- so a reload opens the same document.
    choice = held { push = \c -> held.push c *> rememberChoice c }

    refresh = launchAff_ do
      result <- Api.library
      liftEffect case result of
        Left err -> library.push (Failure (Request.describe err))
        Right view -> do
          -- A remembered profile, target or section may have been deleted
          -- since. Drop what no longer exists before any page reads it.
          current <- held.read
          let kept = existing view current
          when (kept /= current) (choice.push kept)
          library.push (Success view)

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
    , choice
    }

noChoice :: Choice
noChoice = { profile: Nothing, target: Nothing, override: emptyOverride }

-- The choice with everything that is not in the library removed.
existing :: LibraryView -> Choice -> Choice
existing view c =
  let
    profile = c.profile >>= \i -> find (\p -> p.profileId == i) view.viewProfiles
    target = c.target >>= \i -> find (\t -> t.targetId == i) view.viewTargets
    sections = maybe [] (map _.sectionId <<< _.profileSections) profile
    known = filter (_ `elem` sections)
  in
    { profile: _.profileId <$> profile
    , target: _.targetId <$> target
    , override: { overrideOrder: known c.override.overrideOrder, overrideDisabled: known c.override.overrideDisabled }
    }

choiceKey :: String
choiceKey = "curriculum-vitae.choice"

-- Storage can be unavailable or hold something unreadable. Either way the
-- page starts with nothing chosen.
recallChoice :: Effect Choice
recallChoice = do
  saved <- try (window >>= localStorage >>= getItem choiceKey)
  pure (fromMaybe noChoice (either (const Nothing) identity saved >>= readJSON_))

rememberChoice :: Choice -> Effect Unit
rememberChoice c = void (try (window >>= localStorage >>= setItem choiceKey (writeJSON c)))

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
