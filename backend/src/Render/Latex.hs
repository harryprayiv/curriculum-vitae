module Render.Latex (
  latex,
) where

import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as T

import Render.Outline
import Types.Core (DocumentKind (..))
import Types.Style (StyleSheet (..))

-- A document as LaTeX source: one self-contained .tex file that compiles
-- with pdflatex, xelatex or lualatex and needs only packages every TeX
-- distribution carries (geometry, xcolor, enumitem, hyperref, titlesec).
-- It is for people who want to keep editing the document in LaTeX; the
-- PDF this program publishes is made by Typst, not from this file.
--
-- Every text from the library is escaped, so nothing typed into the
-- library can be read as a LaTeX command.
latex :: Outline -> Text
latex o =
  T.unlines $
    [ "\\documentclass[" <> size <> "," <> paper <> "]{article}"
    , "\\usepackage[T1]{fontenc}"
    , "\\usepackage[utf8]{inputenc}"
    , "\\usepackage[margin=0.8in]{geometry}"
    , "\\usepackage{xcolor}"
    , "\\usepackage{enumitem}"
    , "\\usepackage{titlesec}"
    , "\\usepackage[hidelinks]{hyperref}"
    , "\\definecolor{accent}{HTML}{" <> T.toUpper (T.drop 1 (sheetAccent sheet)) <> "}"
    , "\\titleformat{\\section}{\\large\\bfseries\\color{accent}}{}{0pt}{}[\\titlerule]"
    , "\\titlespacing*{\\section}{0pt}{1.2em}{0.6em}"
    , "\\setlist[itemize]{leftmargin=1.2em,itemsep=0.1em,topsep=0.3em}"
    , "\\setlength{\\parindent}{0pt}"
    , "\\setlength{\\parskip}{0.5em}"
    , "\\pagestyle{empty}"
    , "\\begin{document}"
    , ""
    , "{\\LARGE\\bfseries\\color{accent} " <> escape (outName o) <> "}\\par"
    , escape (contactLine " | " o) <> "\\par"
    , ""
    ]
      <> letter
      <> concatMap section (outSections o)
      <> ["\\end{document}"]
  where
    sheet = outSheet o
    paper = if sheetPaper sheet == "a4" then "a4paper" else "letterpaper"
    size = case outKind o of
      Resume -> "10pt"
      CoverLetter -> "11pt"

    letter = case outLetter o of
      Nothing -> []
      Just l ->
        [ "\\bigskip"
        , escape (letterDate l) <> "\\par"
        , T.intercalate "\\\\\n" (map escape (letterTo l)) <> "\\par"
        , "Re: " <> escape (letterRe l) <> "\\par"
        , ""
        ]

    section s =
      ("\\section*{" <> escape (osHeading s) <> "}")
        : concatMap block (osBlocks s)
          <> ["{\\small " <> escape t <> "}\\par" | Just t <- [osMore s]]
          <> [""]

    block b = case b of
      EntryBlock {} ->
        [ "\\textbf{" <> escape (entryHeading b) <> "}\\hfill " <> escape (blockDates b) <> "\\par"
        ]
          <> [ "{\\small " <> T.intercalate " | " (map escape parts) <> "}\\par"
             | let parts = catMaybes [blockWhere b, blockUrl b]
             , not (null parts)
             ]
          <> [escape t <> "\\par" | Just t <- [blockText b]]
          <> ( if null (blockBullets b)
                then []
                else ["\\begin{itemize}"] <> ["  \\item " <> escape t | t <- blockBullets b] <> ["\\end{itemize}"]
             )
          <> ["{\\small " <> escape t <> "}\\par" | Just t <- [blockRoll b]]
          <> ["\\medskip"]
      ParagraphBlock t -> [escape t <> "\\par", ""]
      SkillsBlock group skills ->
        [maybe "" (\g -> "\\textbf{" <> escape g <> ":} ") group <> escape (T.intercalate ", " skills) <> "\\par"]
      ReferenceBlock {} ->
        ["\\textbf{" <> escape (entryHeading b) <> "}\\par", escape (blockRelationship b) <> "\\par"]
          <> ["{\\small " <> escape t <> "}\\par" | Just t <- [blockWorkedOn b]]
          <> [T.intercalate " | " (map escape (blockContact b)) <> "\\par" | not (null (blockContact b))]
          <> ["\\medskip"]

-- Every character LaTeX reads as markup, written as the command that
-- prints it. Line breaks become spaces.
escape :: Text -> Text
escape = T.concatMap one . T.unwords . T.lines
  where
    one = \case
      '\\' -> "\\textbackslash{}"
      '{' -> "\\{"
      '}' -> "\\}"
      '$' -> "\\$"
      '&' -> "\\&"
      '#' -> "\\#"
      '_' -> "\\_"
      '%' -> "\\%"
      '~' -> "\\textasciitilde{}"
      '^' -> "\\textasciicircum{}"
      '<' -> "\\textless{}"
      '>' -> "\\textgreater{}"
      '|' -> "\\textbar{}"
      '"' -> "\\textquotedbl{}"
      c -> T.singleton c
