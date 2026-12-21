module UI.Downloads
  ( downloads
  , exportFormats
  ) where

import Prelude

import API.Editor as Api
import Deku.Control (text_)
import Deku.Core (Nut)
import Deku.DOM as D
import Deku.DOM.Attributes as DA
import Types.Core (Id, SnapshotT)

-- Every format a snapshot downloads in: the file extension, which is how
-- the backend names the format (Types.Export), and the words shown.
exportFormats :: Array { extension :: String, label :: String, hint :: String }
exportFormats =
  [ { extension: "pdf", label: "PDF", hint: "The published PDF, set by Typst" }
  , { extension: "docx", label: "Word", hint: "A .docx file, for recruiters who ask for Word" }
  , { extension: "odt", label: "OpenDocument", hint: "An .odt file, for LibreOffice" }
  , { extension: "rtf", label: "RTF", hint: "Rich text" }
  , { extension: "txt", label: "Plain text", hint: "For the paste boxes of applicant tracking systems" }
  , { extension: "md", label: "Markdown", hint: "CommonMark" }
  , { extension: "html", label: "HTML", hint: "One self-contained page" }
  , { extension: "tex", label: "LaTeX", hint: "Source that compiles with pdflatex, xelatex or lualatex" }
  , { extension: "json", label: "JSON Resume", hint: "The jsonresume.org schema" }
  ]

-- The download links of one snapshot. Each is a plain link; the backend
-- answers with a file and the browser saves it.
downloads :: Id SnapshotT -> Nut
downloads snapshot =
  D.div [ DA.klass_ "downloads" ]
    ( [ D.span [ DA.klass_ "muted" ] [ text_ "Download:" ] ]
        <>
          ( exportFormats <#> \format ->
              D.a
                [ DA.href_ (Api.exportPath snapshot format.extension)
                , DA.title_ format.hint
                , DA.download_ ""
                ]
                [ text_ format.label ]
          )
    )
