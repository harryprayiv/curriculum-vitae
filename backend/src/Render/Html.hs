module Render.Html (
  sharePage,
  notFoundPage,
  formatDates,
  formatDay,
  rollLine,
  skillLineText,
) where

import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Lazy as LT
import Data.Time (Day, toGregorian)

import Types.Compose
import Types.Core

-- The page the share route serves for a snapshot. It is built from the
-- stored ResolvedDocument and nothing else: no script, no link back to the
-- editor, no identifier other than what the document itself contains.
sharePage :: Text -> ResolvedDocument -> LT.Text
sharePage pdfHref document =
  LT.fromStrict . T.concat $
    [ "<!doctype html><html lang=\"en\"><head><meta charset=\"utf-8\">"
    , "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">"
    , "<meta name=\"robots\" content=\"noindex\">"
    , "<title>" <> escape (identityName identity) <> "</title>"
    , "<style>" <> style <> "</style></head><body><main>"
    , "<header><h1>" <> escape (identityName identity) <> "</h1>"
    , "<p class=\"contact\">" <> T.intercalate " &middot; " (map contact (identityContacts identity)) <> "</p></header>"
    , letterHead
    , T.concat (map section (rdSections document))
    , "<footer><a href=\"" <> escape pdfHref <> "\">Download PDF</a></footer>"
    , "</main></body></html>"
    ]
  where
    identity = rdIdentity document

    -- Only a cover letter shows who it is addressed to.
    letterHead = case (rdKind document, rdRecipient document) of
      (CoverLetter, Just r) ->
        T.concat
          [ "<div class=\"recipient\"><p>" <> escape (formatDay (recipientDate r)) <> "</p><p>"
          , maybe "" (\c -> escape c <> "<br>") (recipientContact r)
          , escape (recipientCompany r)
          , "</p><p>Re: " <> escape (recipientRole r) <> "</p></div>"
          ]
      _ -> ""

    contact line = escape (contactValue line)

    section s =
      "<section><h2>" <> escape (rsHeading s) <> "</h2>" <> body (rsBody s) <> "</section>"

    body = \case
      EntriesBody entries -> T.concat (map entry entries)
      ParagraphsBody paragraphs -> T.concat ["<p>" <> escape (resolvedText (rpText p)) <> "</p>" | p <- paragraphs]
      SkillsBody ls -> T.concat ["<p class=\"skills\">" <> escape (skillLineText l) <> "</p>" | l <- ls]
      ReferencesBody rs -> T.concat (map reference rs)

    reference r =
      T.concat
        [ "<article><h3>" <> escape (refName r) <> "</h3>"
        , "<div class=\"where\">" <> escape (T.intercalate ", " (catMaybes [refTitle r, refOrganisation r])) <> "</div>"
        , "<p>" <> escape (refRelationship r) <> "</p>"
        , if null (refWorkedOn r) then "" else "<p class=\"roll\">Worked together on " <> escape (T.intercalate ", " (refWorkedOn r)) <> "</p>"
        , T.concat ["<div class=\"where\">" <> escape v <> "</div>" | Just v <- [refEmail r, refPhone r]]
        , "</article>"
        ]

    entry e =
      T.concat
        [ "<article><div class=\"head\"><h3>" <> escape (reTitle e)
        , maybe "" (\o -> ", " <> escape o) (reOrganisation e)
        , "</h3><span class=\"dates\">" <> escape (formatDates (reDates e)) <> "</span></div>"
        , maybe "" (\l -> "<div class=\"where\">" <> escape l <> "</div>") (reLocation e)
        , maybe "" (\d -> "<p>" <> escape (resolvedText d) <> "</p>") (reDescription e)
        , if null (reBullets e)
            then ""
            else "<ul>" <> T.concat ["<li>" <> escape (resolvedText (rbText b)) <> "</li>" | b <- reBullets e] <> "</ul>"
        , if null (reRoll e) then "" else "<p class=\"roll\">" <> escape (rollLine (reRoll e)) <> "</p>"
        , "</article>"
        ]

    style =
      "body{font-family:Georgia,serif;color:#1a1a1a;margin:0;background:#f4f2ee}\
      \main{max-width:46rem;margin:2rem auto;padding:2.5rem 3rem;background:#fff}\
      \h1{font-size:1.9rem;margin:0}h2{font-size:1rem;letter-spacing:.08em;text-transform:uppercase;\
      \border-bottom:1px solid #999;padding-bottom:.2rem;margin:1.6rem 0 .6rem}\
      \h3{font-size:1rem;margin:0}.contact{margin:.3rem 0 0;color:#444}\
      \.head{display:flex;justify-content:space-between;gap:1rem}.dates,.where{color:#555;font-size:.9rem}\
      \article{margin-bottom:.9rem}p{margin:.3rem 0;line-height:1.45}ul{margin:.3rem 0;padding-left:1.2rem}\
      \li{line-height:1.45}footer{margin-top:2rem;font-size:.9rem}.recipient{margin-top:1.6rem}\
      \.roll{font-size:.9rem;color:#333}"

-- A skills line: "Lighting control: grandMA3, ETC Eos", or the skills alone
-- when they have no group.
skillLineText :: SkillLine -> Text
skillLineText l = maybe "" (<> ": ") (slGroup l) <> T.intercalate ", " (map skName (slSkills l))

-- A roll as one line: "Patriots Day (2016), Ted 2 (2015)". An undated
-- entry is its title alone.
rollLine :: [RollItem] -> Text
rollLine = T.intercalate ", " . map item
  where
    item i
      | T.null (riYears i) = riTitle i
      | otherwise = riTitle i <> " (" <> riYears i <> ")"

-- "December 19, 2026".
formatDay :: Day -> Text
formatDay day =
  let (y, m, d) = toGregorian day
      names =
        ["January", "February", "March", "April", "May", "June", "July", "August", "September", "October", "November", "December"]
      name = case drop (m - 1) names of
        (n : _) | m >= 1 -> n
        _ -> ""
   in name <> " " <> T.pack (show d) <> ", " <> T.pack (show y)

notFoundPage :: LT.Text
notFoundPage =
  "<!doctype html><html lang=\"en\"><head><meta charset=\"utf-8\"><title>Not found</title></head>\
  \<body><p>This link is not valid.</p></body></html>"

-- "Mar 2020 to Present", "Mar 2020" for a single month, "2014" for a
-- single year-only date, empty when undated.
formatDates :: DateRange -> Text
formatDates = \case
  Undated -> ""
  Dated start end -> case end of
    Present -> month start <> " to Present"
    Until finish
      | finish == start -> month start
      | otherwise -> month start <> " to " <> month finish
  where
    month ym = maybe "" (\m -> name m <> " ") (ymMonth ym) <> T.pack (show (ymYear ym))
    name m = case drop (m - 1) names of
      (n : _) | m >= 1 -> n
      _ -> ""
    names = ["Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"]

escape :: Text -> Text
escape = T.concatMap $ \case
  '&' -> "&amp;"
  '<' -> "&lt;"
  '>' -> "&gt;"
  '"' -> "&quot;"
  '\'' -> "&#39;"
  c -> T.singleton c
