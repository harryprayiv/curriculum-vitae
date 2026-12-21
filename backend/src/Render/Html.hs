module Render.Html (
  sharePage,
  standalonePage,
  notFoundPage,
) where

import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Lazy as LT

import Render.Outline
import Types.Style (StyleSheet (..))

-- The page the share route serves for a snapshot. It is built from the
-- stored document and nothing else: no script, no link back to the editor,
-- no identifier other than what the document itself contains. Its only
-- links are to the same snapshot as a PDF, a Word file and plain text.
sharePage :: Text -> Outline -> LT.Text
sharePage token = page (Just token)

-- The same page with no link in it, as a file to keep or to convert. It is
-- also what the office formats are converted from, so it uses headings,
-- paragraphs and lists and no layout tables.
standalonePage :: Outline -> LT.Text
standalonePage = page Nothing

page :: Maybe Text -> Outline -> LT.Text
page pdfHref o =
  LT.fromStrict . T.concat $
    [ "<!doctype html><html lang=\"en\"><head><meta charset=\"utf-8\">"
    , "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">"
    , "<meta name=\"robots\" content=\"noindex\">"
    , "<title>" <> escape (outName o) <> "</title>"
    , "<style>" <> style (outSheet o) <> "</style></head><body><main>"
    , "<header><h1>" <> escape (outName o) <> "</h1>"
    , "<p class=\"contact\">" <> T.intercalate " &middot; " (map escape (outContacts o)) <> "</p>"
    , if null (outAddress o) then "" else "<p class=\"contact\">" <> escape (T.intercalate ", " (outAddress o)) <> "</p>"
    , "</header>"
    , letter
    , T.concat (map section (outSections o))
    , maybe "" downloads pdfHref
    , "</main></body></html>"
    ]
  where
    -- The links are relative to the page's own address, /s/<token>.
    downloads token =
      "<footer>Download: "
        <> T.intercalate
          " &middot; "
          [ "<a href=\"" <> escape (token <> "/" <> path) <> "\">" <> label <> "</a>"
          | (path, label) <- [("pdf", "PDF"), ("docx", "Word"), ("txt", "Plain text")]
          ]
        <> "</footer>"

    letter = case outLetter o of
      Nothing -> ""
      Just l ->
        T.concat
          [ "<div class=\"recipient\"><p>" <> escape (letterDate l) <> "</p><p>"
          , T.intercalate "<br>" (map escape (letterTo l))
          , "</p><p>Re: " <> escape (letterRe l) <> "</p></div>"
          ]

    section s =
      "<section><h2>"
        <> escape (osHeading s)
        <> "</h2>"
        <> T.concat (map block (osBlocks s))
        <> maybe "" (\t -> "<p class=\"roll\">" <> escape t <> "</p>") (osMore s)
        <> "</section>"

    block b = case b of
      EntryBlock {} ->
        T.concat
          [ "<article><h3>" <> escape (entryHeading b) <> "</h3>"
          , meta (catMaybes [present (blockDates b), blockWhere b, blockUrl b])
          , maybe "" (\d -> "<p>" <> escape d <> "</p>") (blockText b)
          , if null (blockBullets b)
              then ""
              else "<ul>" <> T.concat ["<li>" <> escape t <> "</li>" | t <- blockBullets b] <> "</ul>"
          , maybe "" (\r -> "<p class=\"roll\">" <> escape r <> "</p>") (blockRoll b)
          , "</article>"
          ]
      ParagraphBlock t -> "<p>" <> escape t <> "</p>"
      SkillsBlock group skills ->
        "<p class=\"skills\">"
          <> maybe "" (\g -> "<strong>" <> escape g <> ":</strong> ") group
          <> escape (T.intercalate ", " skills)
          <> "</p>"
      ReferenceBlock {} ->
        T.concat
          [ "<article><h3>" <> escape (entryHeading b) <> "</h3>"
          , "<p>" <> escape (blockRelationship b) <> "</p>"
          , maybe "" (\w -> "<p class=\"roll\">" <> escape w <> "</p>") (blockWorkedOn b)
          , meta (blockContact b)
          , "</article>"
          ]

    meta parts =
      if null parts then "" else "<p class=\"meta\">" <> T.intercalate " &middot; " (map escape parts) <> "</p>"

    present t = if T.null t then Nothing else Just t

-- The page's own stylesheet. The accent colour and the scale come from the
-- document's style sheet; the fonts are generic families, because the page
-- may load nothing from anywhere.
style :: StyleSheet -> Text
style sheet =
  T.concat
    [ ":root{--accent:" <> sheetAccent sheet <> ";--scale:" <> T.pack (show (sheetScale sheet)) <> "}"
    , "body{font-family:" <> family <> ";color:#1a1a1a;margin:0;background:#f4f2ee;font-size:calc(16px*var(--scale))}"
    , "main{max-width:46rem;margin:2rem auto;padding:2.5rem 3rem;background:#fff}"
    , "h1{font-size:1.9rem;margin:0;color:var(--accent)}"
    , "h2{font-size:1rem;letter-spacing:.08em;text-transform:uppercase;color:var(--accent);"
    , "border-bottom:1px solid var(--accent);padding-bottom:.2rem;margin:1.6rem 0 .6rem}"
    , "h3{font-size:1rem;margin:0}.contact{margin:.3rem 0 0;color:#444}"
    , ".meta{color:#555;font-size:.9rem;margin:.1rem 0}"
    , "article{margin-bottom:.9rem}p{margin:.3rem 0;line-height:1.45}ul{margin:.3rem 0;padding-left:1.2rem}"
    , "li{line-height:1.45}footer{margin-top:2rem;font-size:.9rem}.recipient{margin-top:1.6rem}"
    , ".roll{font-size:.9rem;color:#333}"
    , "@media (max-width:40rem){main{margin:0;padding:1.5rem 1.2rem}}"
    , "@media print{body{background:#fff}main{margin:0;padding:0;max-width:none}footer{display:none}}"
    ]
  where
    family = case sheetBodyFont sheet of
      Just "Inter" -> "system-ui,-apple-system,'Segoe UI',Helvetica,Arial,sans-serif"
      _ -> "Georgia,'Times New Roman',serif"

notFoundPage :: LT.Text
notFoundPage =
  "<!doctype html><html lang=\"en\"><head><meta charset=\"utf-8\"><title>Not found</title></head>\
  \<body><p>This link is not valid.</p></body></html>"

escape :: Text -> Text
escape = T.concatMap $ \case
  '&' -> "&amp;"
  '<' -> "&lt;"
  '>' -> "&gt;"
  '"' -> "&quot;"
  '\'' -> "&#39;"
  c -> T.singleton c
