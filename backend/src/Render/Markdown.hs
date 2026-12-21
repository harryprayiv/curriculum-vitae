module Render.Markdown (
  markdown,
) where

import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as T

import Render.Outline

-- A document as Markdown (CommonMark). Headings, paragraphs and bullet
-- lists only, so it reads as plain text and pastes into anything that
-- takes Markdown.
--
-- Text from the library is escaped, so a bullet that starts with "#" or
-- holds "*" prints as typed and is never read as markup.
markdown :: Outline -> Text
markdown o =
  T.intercalate "\n\n" (filter (not . T.null) (header <> letter <> concatMap section (outSections o))) <> "\n"
  where
    header =
      [ "# " <> escape (outName o)
      , escape (contactLine " | " o)
      ]

    letter = case outLetter o of
      Nothing -> []
      Just l ->
        [ escape (letterDate l)
        , T.intercalate "  \n" (map escape (letterTo l))
        , "Re: " <> escape (letterRe l)
        ]

    section s = ("## " <> escape (osHeading s)) : concatMap block (osBlocks s) <> maybe [] (pure . escape) (osMore s)

    block b = case b of
      EntryBlock {} ->
        catMaybes
          [ Just ("### " <> escape (entryHeading b))
          , nonEmpty (T.intercalate " | " (map escape (catMaybes [present (blockDates b), blockWhere b, blockUrl b])))
          , escape <$> blockText b
          , nonEmpty (T.intercalate "\n" ["- " <> escape t | t <- blockBullets b])
          , escape <$> blockRoll b
          ]
      ParagraphBlock t -> [escape t]
      SkillsBlock group skills ->
        [maybe "" (\g -> "**" <> escape g <> ":** ") group <> escape (T.intercalate ", " skills)]
      ReferenceBlock {} ->
        catMaybes
          [ Just ("### " <> escape (entryHeading b))
          , Just (escape (blockRelationship b))
          , escape <$> blockWorkedOn b
          , nonEmpty (T.intercalate " | " (map escape (blockContact b)))
          ]

    present t = if T.null t then Nothing else Just t
    nonEmpty = present

-- Backslash-escape every character CommonMark can read as markup, and the
-- dollar sign, which some Markdown readers take as the start of maths. Line
-- breaks inside a text become spaces, because a line break would end the
-- block the text is in.
escape :: Text -> Text
escape = T.concatMap one . T.unwords . T.lines
  where
    one c
      | c `elem` ("\\`*_{}[]<>()#+-.!|~$" :: String) = T.pack ['\\', c]
      | otherwise = T.singleton c
