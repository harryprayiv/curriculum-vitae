module Domain.Lint (
  lintText,
  lintLibrary,
) where

import qualified Data.Char as Char
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T

import Domain.Library (Library (..))
import Types.Compose
import Types.Core
import Types.Id (Id)

-- The warnings for one text. Lint only ever produces warnings; nothing in
-- resolution, rendering or publishing looks at them.
lintText :: [LintSetting] -> LintScope -> ItemRef -> Id Register -> Text -> [LintWarning]
lintText settings scope item register text
  | T.null (T.strip text) = []
  | otherwise =
      [ LintWarning item register (lintRule setting) message
      | setting <- settings
      , scope `elem` lintScopes setting
      , Just message <- [violation (lintRule setting)]
      ]
  where
    tokens = filter (not . T.null) (T.split (not . Char.isAlpha) (T.toLower text))
    lowered = T.toLower text

    violation = \case
      MaxLength n
        | T.length text > n ->
            Just (T.pack (show (T.length text)) <> " characters; the limit is " <> T.pack (show n) <> ".")
        | otherwise -> Nothing
      StartsWithVerb verbs -> case tokens of
        (first : _) | first `notElem` map T.toLower verbs -> Just ("Starts with \"" <> first <> "\", which is not in the verb list.")
        _ -> Nothing
      NoFirstPerson -> case filter (`elem` firstPerson) tokens of
        (w : _) -> Just ("Uses the first person (\"" <> w <> "\").")
        [] -> Nothing
      BannedWords ws -> case filter (present . T.toLower) ws of
        (w : _) -> Just ("Uses the banned word \"" <> w <> "\".")
        [] -> Nothing

    present w
      | T.any Char.isSpace w = w `T.isInfixOf` lowered
      | otherwise = w `elem` tokens

    firstPerson = ["i", "me", "my", "mine", "myself", "we", "our", "ours", "us"]

-- Warnings for every variant of every item.
lintLibrary :: Library -> [LintWarning]
lintLibrary lib =
  concat
    [ variants LintDescriptions (EntryRef (entryId e)) (entryDescription e)
    | e <- Map.elems (libEntries lib)
    ]
    <> concat
      [ variants LintBullets (BulletRef (bulletId b)) (bulletText b)
      | b <- Map.elems (libBullets lib)
      ]
    <> concat
      [ variants LintParagraphs (ParagraphRef (paragraphId p)) (paragraphText p)
      | p <- Map.elems (libParagraphs lib)
      ]
  where
    variants scope item =
      concatMap (\v -> lintText (libLint lib) scope item (variantRegister v) (variantText v))
