module UI.Theme
  ( Theme(..)
  , loadTheme
  , themeToggle
  ) where

import Prelude

import Data.Either (either)
import Data.Maybe (Maybe(..))
import Data.Tuple.Nested ((/\))
import Deku.Control (text_)
import Deku.Core (Nut)
import Deku.DOM as D
import Deku.DOM.Attributes as DA
import Deku.DOM.Listeners as DL
import Deku.Do as Deku
import Deku.Hooks (useHot)
import Effect (Effect)
import Effect.Exception (try)
import Web.DOM.Document (documentElement)
import Web.DOM.Element (removeAttribute, setAttribute)
import Web.HTML (window)
import Web.HTML.HTMLDocument (toDocument)
import Web.HTML.Window (document, localStorage)
import Web.Storage.Storage (getItem, setItem)

-- Day and night. FollowSystem takes whichever the operating system is
-- set to; Day and Night hold the editor to one whatever the system says.
--
-- The stylesheet does the work. Day and Night put data-theme="light" or
-- "dark" on the page's root element; FollowSystem removes the attribute
-- and the stylesheet's prefers-color-scheme rule decides. The choice is
-- kept in this browser's local storage, so it is per browser and never
-- reaches the backend.
data Theme = FollowSystem | Day | Night

derive instance Eq Theme

themes :: Array Theme
themes = [ FollowSystem, Day, Night ]

label :: Theme -> String
label = case _ of
  FollowSystem -> "Auto"
  Day -> "Day"
  Night -> "Night"

hint :: Theme -> String
hint = case _ of
  FollowSystem -> "Follow the system's light or dark setting"
  Day -> "Always light"
  Night -> "Always dark"

stored :: Theme -> String
stored = case _ of
  FollowSystem -> "system"
  Day -> "light"
  Night -> "dark"

key :: String
key = "curriculum-vitae.theme"

-- Put a theme on the page.
putTheme :: Theme -> Effect Unit
putTheme theme = do
  root <- window >>= document >>= (documentElement <<< toDocument)
  case root of
    Nothing -> pure unit
    Just element -> case theme of
      FollowSystem -> removeAttribute "data-theme" element
      _ -> setAttribute "data-theme" (stored theme) element

-- The theme chosen in this browser before, applied to the page. Called
-- once at start. Local storage can be switched off in a browser, and
-- reading it then throws; the theme is then FollowSystem and the toggle
-- still works until the page is closed.
loadTheme :: Effect Theme
loadTheme = do
  saved <- try (window >>= localStorage >>= getItem key)
  let
    theme = case either (const Nothing) identity saved of
      Just "light" -> Day
      Just "dark" -> Night
      _ -> FollowSystem
  putTheme theme
  pure theme

choose :: Theme -> Effect Unit
choose theme = do
  putTheme theme
  void (try (window >>= localStorage >>= setItem key (stored theme)))

-- Three buttons, the current one marked. The state is one Poll; choosing
-- applies the theme, saves it and pushes the Poll.
themeToggle :: Theme -> Nut
themeToggle initial = Deku.do
  setTheme /\ theme <- useHot initial
  D.div [ DA.klass_ "theme", DA.role_ "group", DA.ariaLabel_ "Day or night" ]
    ( themes <#> \t ->
        D.button
          [ DA.xtype_ "button"
          , DA.title_ (hint t)
          , DA.klass (theme <#> \current -> if current == t then "theme-option chosen" else "theme-option")
          , DL.click_ \_ -> choose t *> setTheme t
          ]
          [ text_ (label t) ]
    )
