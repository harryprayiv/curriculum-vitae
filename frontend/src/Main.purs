module Main (main) where

import Prelude

import Data.Tuple (Tuple(..), fst, snd)
import Deku.Control (text_)
import UI.Theme (loadTheme)
import Deku.Core (Nut)
import Deku.DOM as D
import Deku.DOM.Attributes as DA
import Deku.Hooks (cycle, (<#~>))
import Deku.Toplevel (runInBody)
import Effect (Effect)
import Pages.Applications as Applications
import Pages.Composer as Compose
import Pages.Coverage as Coverage
import Pages.Why as Why
import Pages.Entries as Entries
import Pages.ImportReview as Import
import Pages.Paragraphs as Paragraphs
import Pages.Profiles as Profiles
import Pages.Settings as Settings
import Pages.Snapshots as Snapshots
import Pages.Targets as Targets
import Pages.People as People
import Pages.WorkLog as WorkLog
import Pages.Vocabulary as Vocabulary
import Route (Route(..), nav, route)
import Routing.Duplex (parse)
import Routing.Hash (getHash, matchesWith, setHash)
import Store (Notice(..), Store, newStore)
import UI.Field (smallButton)
import Utils.Hot (newHot)
import Utils.SSE (openSSE)

-- How the app is put together.
--
-- There is one Store. It holds the library as the backend last sent it.
-- Every page is built when its route is entered and is given the Store.
-- A page shows the library, sends commands, and reads the library again;
-- it never changes the library itself.
--
-- The backend's event stream says when the log has grown. Each message
-- makes the Store read the library again, so a second browser window, or
-- an import that changed the library, shows up without a reload.
--
-- The editor has no sign-in. It is meant to be reachable on the LAN only.
main :: Effect Unit
main = do
  -- Day or night, as chosen in this browser before, before anything is drawn.
  theme <- loadTheme
  store <- newStore
  current <- newHot (Tuple Compose (mempty :: Nut))
  let
    pageFor :: Route -> Effect Nut
    pageFor = case _ of
      Compose -> Compose.page store
      Entries -> Entries.page store
      Paragraphs -> Paragraphs.page store
      Vocabulary -> Vocabulary.page store
      Profiles -> Profiles.page store
      Targets -> Targets.page store
      Snapshots -> Snapshots.page store
      Applications -> Applications.page store
      Import -> Import.page store
      WorkLog -> WorkLog.page store
      People -> People.page store
      Why -> Why.page store
      Coverage -> Coverage.page store
      Settings -> Settings.page store

  -- An address with no fragment is the composer.
  getHash >>= \hash -> when (hash == "") (setHash "/")

  void $ matchesWith (parse route) \_ r -> do
    nut <- pageFor r
    current.push (Tuple r nut)

  void $ runInBody
    ( D.div [ DA.klass_ "app" ]
        [ nav theme (fst <$> current.poll)
        , D.div [ DA.klass_ "app-main" ]
            [ noticeBar store
            , D.main_ [ cycle (snd <$> current.poll) ]
            ]
        ]
    )

  store.refresh
  void $ openSSE "/api/events" \_ -> store.refresh

noticeBar :: Store -> Nut
noticeBar store =
  store.notice <#~> case _ of
    Quiet -> D.div_ []
    Good message -> bar "notice good" message
    Bad message -> bar "notice bad" message
  where
  bar klass message =
    D.div [ DA.klass_ klass ]
      [ D.span_ [ text_ message ]
      , smallButton "Dismiss" (store.say Quiet)
      ]
