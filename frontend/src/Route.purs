module Route
  ( Route(..)
  , route
  , nav
  ) where

import Prelude hiding ((/))

import Data.Generic.Rep (class Generic)
import Deku.Control (text_)
import Deku.Core (Nut)
import Deku.DOM as D
import Deku.DOM.Attributes as DA
import FRP.Poll (Poll)
import Routing.Duplex (RouteDuplex', root)
import Routing.Duplex.Generic as G
import Routing.Duplex.Generic.Syntax ((/))

data Route
  = Compose
  | Entries
  | Paragraphs
  | Vocabulary
  | Profiles
  | Targets
  | Snapshots
  | Applications
  | Import
  | WorkLog
  | People
  | Coverage
  | Settings

derive instance Eq Route
derive instance Generic Route _

route :: RouteDuplex' Route
route = root $ G.sum
  { "Compose": G.noArgs
  , "Entries": "entries" / G.noArgs
  , "Paragraphs": "paragraphs" / G.noArgs
  , "Vocabulary": "tags" / G.noArgs
  , "Profiles": "profiles" / G.noArgs
  , "Targets": "targets" / G.noArgs
  , "Snapshots": "snapshots" / G.noArgs
  , "Applications": "applications" / G.noArgs
  , "Import": "import" / G.noArgs
  , "WorkLog": "worklog" / G.noArgs
  , "People": "people" / G.noArgs
  , "Coverage": "coverage" / G.noArgs
  , "Settings": "settings" / G.noArgs
  }

links :: Array { to :: Route, href :: String, label :: String }
links =
  [ { to: Compose, href: "#/", label: "Compose" }
  , { to: Entries, href: "#/entries", label: "Entries" }
  , { to: Paragraphs, href: "#/paragraphs", label: "Paragraphs" }
  , { to: Vocabulary, href: "#/tags", label: "Tags and audiences" }
  , { to: People, href: "#/people", label: "People" }
  , { to: Profiles, href: "#/profiles", label: "Profiles" }
  , { to: Targets, href: "#/targets", label: "Targets" }
  , { to: Snapshots, href: "#/snapshots", label: "Snapshots" }
  , { to: Applications, href: "#/applications", label: "Applications" }
  , { to: Import, href: "#/import", label: "Import" }
  , { to: WorkLog, href: "#/worklog", label: "Work log" }
  , { to: Coverage, href: "#/coverage", label: "Coverage" }
  , { to: Settings, href: "#/settings", label: "Settings" }
  ]

nav :: Poll Route -> Nut
nav current =
  D.nav [ DA.klass_ "nav" ]
    ( [ D.span [ DA.klass_ "brand" ] [ text_ "curriculum-vitae" ] ]
        <>
          ( links <#> \link ->
              D.a
                [ DA.href_ link.href
                , DA.klass (current <#> \r -> if r == link.to then "nav-link active" else "nav-link")
                ]
                [ text_ link.label ]
          )
    )
