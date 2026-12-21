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
import UI.Theme (Theme, themeToggle)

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
  | Why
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
  , "Why": "why" / G.noArgs
  , "Coverage": "coverage" / G.noArgs
  , "Settings": "settings" / G.noArgs
  }

-- The pages in the order the work goes: compose, the library the
-- documents are made from, how documents are shaped, what was published,
-- and the tools around them.
type Link = { to :: Route, href :: String, label :: String }

groups :: Array { title :: String, links :: Array Link }
groups =
  [ { title: "Documents"
    , links:
        [ { to: Compose, href: "#/", label: "Compose" }
        , { to: Snapshots, href: "#/snapshots", label: "Snapshots" }
        , { to: Applications, href: "#/applications", label: "Applications" }
        ]
    }
  , { title: "Library"
    , links:
        [ { to: Entries, href: "#/entries", label: "Entries" }
        , { to: Paragraphs, href: "#/paragraphs", label: "Paragraphs" }
        , { to: People, href: "#/people", label: "People" }
        , { to: Vocabulary, href: "#/tags", label: "Tags and audiences" }
        , { to: WorkLog, href: "#/worklog", label: "Work log" }
        ]
    }
  , { title: "Shape"
    , links:
        [ { to: Profiles, href: "#/profiles", label: "Profiles and styles" }
        , { to: Targets, href: "#/targets", label: "Targets" }
        ]
    }
  , { title: "Tools"
    , links:
        [ { to: Import, href: "#/import", label: "Import" }
        , { to: Why, href: "#/why", label: "Why" }
        , { to: Coverage, href: "#/coverage", label: "Coverage" }
        , { to: Settings, href: "#/settings", label: "Settings" }
        ]
    }
  ]

nav :: Theme -> Poll Route -> Nut
nav theme current =
  D.nav [ DA.klass_ "nav" ]
    ( [ D.span [ DA.klass_ "brand" ] [ text_ "curriculum-vitae", D.small_ [ text_ "version 2.2" ] ] ]
        <>
          ( groups <#> \group ->
              D.div [ DA.klass_ "nav-group" ]
                ( [ D.div [ DA.klass_ "nav-group-title" ] [ text_ group.title ] ]
                    <>
                      ( group.links <#> \link ->
                          D.a
                            [ DA.href_ link.href
                            , DA.klass (current <#> \r -> if r == link.to then "nav-link active" else "nav-link")
                            ]
                            [ text_ link.label ]
                      )
                )
          )
        <> [ themeToggle theme ]
    )
