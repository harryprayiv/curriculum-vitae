module Render.PlainText (
  plainText,
) where

import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as T

import Render.Outline

-- A document as plain text, for the paste boxes of applicant tracking
-- systems. One column, headings in capitals, bullets as "- ", no tabs and
-- no characters outside the text itself. Lines are not wrapped: a paste
-- box wraps them, and a hard wrap would leave ragged lines there.
plainText :: Outline -> Text
plainText o =
  T.intercalate "\n\n" (filter (not . T.null) (header <> letter <> concatMap section (outSections o))) <> "\n"
  where
    header = [T.intercalate "\n" (filter (not . T.null) [flat (outName o), flat (contactLine " | " o)])]

    letter = case outLetter o of
      Nothing -> []
      Just l ->
        [ flat (letterDate l)
        , T.intercalate "\n" (map flat (letterTo l))
        , "Re: " <> flat (letterRe l)
        ]

    section s = T.toUpper (flat (osHeading s)) : map block (osBlocks s) <> maybe [] (pure . flat) (osMore s)

    block b =
      T.intercalate "\n" . filter (not . T.null) $ case b of
        EntryBlock {} ->
          [ flat (entryHeading b)
          , T.intercalate " | " (map flat (catMaybes [present (blockDates b), blockWhere b, blockUrl b]))
          , maybe "" flat (blockText b)
          ]
            <> ["- " <> flat t | t <- blockBullets b]
            <> [maybe "" flat (blockRoll b)]
        ParagraphBlock t -> [flat t]
        SkillsBlock group skills -> [maybe "" (\g -> flat g <> ": ") group <> flat (T.intercalate ", " skills)]
        ReferenceBlock {} ->
          [ flat (entryHeading b)
          , flat (blockRelationship b)
          , maybe "" flat (blockWorkedOn b)
          , T.intercalate " | " (map flat (blockContact b))
          ]

    present t = if T.null t then Nothing else Just t

-- One line: line breaks and tabs inside a text become single spaces.
flat :: Text -> Text
flat = T.unwords . T.words
