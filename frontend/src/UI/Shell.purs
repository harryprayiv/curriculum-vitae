module UI.Shell
  ( page
  , card
  , row
  , muted
  , heading
  , whenLoaded
  , optional
  , present
  , libraryOf
  ) where

import Prelude

import Data.Maybe (Maybe(..))
import Data.String (trim)
import Deku.Control (text_)
import Deku.Core (Nut)
import Deku.DOM as D
import Deku.DOM.Attributes as DA
import Deku.Hooks ((<#~>))
import Store (Store)
import Types.Api (LibraryView)
import Types.RemoteData (RemoteData(..))

page :: String -> Array Nut -> Nut
page title body = D.section [ DA.klass_ "page" ] ([ D.h1_ [ text_ title ] ] <> body)

card :: Array Nut -> Nut
card = D.div [ DA.klass_ "card" ]

row :: Array Nut -> Nut
row = D.div [ DA.klass_ "row" ]

muted :: String -> Nut
muted t = D.span [ DA.klass_ "muted" ] [ text_ t ]

heading :: String -> Nut
heading t = D.h2_ [ text_ t ]

-- Show something built from the library, and build it again each time the
-- library is read. Open editors are not placed inside this: an editor holds
-- a draft, and a rebuild would throw the draft away.
whenLoaded :: Store -> (LibraryView -> Nut) -> Nut
whenLoaded store view =
  store.library <#~> case _ of
    NotAsked -> D.div_ []
    Loading -> D.div [ DA.klass_ "muted" ] [ text_ "Loading the library." ]
    Failure reason -> D.div [ DA.klass_ "notice bad" ] [ text_ reason ]
    Success library -> view library

-- Empty or blank text is an absent optional field.
optional :: String -> Maybe String
optional t = if trim t == "" then Nothing else Just (trim t)

present :: Maybe String -> String
present = case _ of
  Just t -> t
  Nothing -> ""

libraryOf :: RemoteData LibraryView -> Maybe LibraryView
libraryOf = case _ of
  Success library -> Just library
  _ -> Nothing
