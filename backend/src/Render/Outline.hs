module Render.Outline (
  Outline (..),
  LetterHead (..),
  OutlineSection (..),
  Block (..),
  outline,
  entryHeading,
  referenceRole,
  contactLine,
  formatDay,
  fileStem,
) where

import Data.Char (isAlphaNum, isAscii)
import Data.Maybe (catMaybes, fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (Day, toGregorian)

import Domain.Sheet (dateText, defaultSheet)
import Types.Compose
import Types.Core
import Types.Style (DateStyle (..), StyleSheet)

-- A resolved document as the things a reader sees, in reading order, with
-- every decision about wording already made: dates are text, a roll is one
-- line, a skills line is a heading and its skills. Every text renderer
-- (Markdown, plain text, LaTeX, HTML) prints an Outline, so they cannot
-- disagree about what a document says; they differ only in markup.
--
-- An Outline is built from the ResolvedDocument and nothing else. Nothing
-- here filters, ranks or chooses.
data Outline = Outline
  { outKind :: DocumentKind
  , outName :: Text
  , outContacts :: [Text]
  , outAddress :: [Text]
  , outLetter :: Maybe LetterHead
  , outSections :: [OutlineSection]
  , outSheet :: StyleSheet
  }
  deriving stock (Eq, Show)

-- What a cover letter prints above its paragraphs.
data LetterHead = LetterHead
  { letterDate :: Text
  , letterTo :: [Text]
  , letterRe :: Text
  }
  deriving stock (Eq, Show)

-- osMore is the section's line about the items it had no room for,
-- "and 12 more", when it has one.
data OutlineSection = OutlineSection
  { osHeading :: Text
  , osBlocks :: [Block]
  , osMore :: Maybe Text
  }
  deriving stock (Eq, Show)

data Block
  = EntryBlock
      { blockKind :: EntryKind
      , blockTitle :: Text
      , blockOrganisation :: Maybe Text
      , blockDates :: Text
      , blockWhere :: Maybe Text
      , blockUrl :: Maybe Text
      , blockText :: Maybe Text
      , blockBullets :: [Text]
      , blockRoll :: Maybe Text
      }
  | ParagraphBlock Text
  | SkillsBlock (Maybe Text) [Text]
  | ReferenceBlock
      { blockName :: Text
      , blockRole :: Maybe Text
      , blockRelationship :: Text
      , blockWorkedOn :: Maybe Text
      , blockContact :: [Text]
      }
  deriving stock (Eq, Show)

outline :: ResolvedDocument -> Outline
outline document =
  Outline
    { outKind = rdKind document
    , outName = identityName identity
    , outContacts = map contactValue (identityContacts identity)
    , outAddress = fromMaybe [] (rdAddress document)
    , outLetter = letter
    , outSections = map section (rdSections document)
    , outSheet = fromMaybe defaultSheet (rdStyle document)
    }
  where
    identity = rdIdentity document

    -- Only a cover letter shows who it is addressed to.
    letter = case (rdKind document, rdRecipient document) of
      (CoverLetter, Just r) ->
        Just
          LetterHead
            { letterDate = formatDay (recipientDate r)
            , letterTo =
                catMaybes [recipientContact r]
                  <> [recipientCompany r]
                  <> fromMaybe [] (rdRecipientAddress document)
            , letterRe = recipientRole r
            }
      _ -> Nothing

    section s = OutlineSection (rsHeading s) (blocks (rsBody s)) (rsMore s)

    blocks = \case
      EntriesBody entries -> map entry entries
      ParagraphsBody paragraphs -> [ParagraphBlock (resolvedText (rpText p)) | p <- paragraphs]
      SkillsBody ls -> [SkillsBlock (slGroup l) (map skName (slSkills l)) | l <- ls]
      ReferencesBody rs -> map reference rs

    entry e =
      EntryBlock
        { blockKind = reKind e
        , blockTitle = reTitle e
        , blockOrganisation = reOrganisation e
        , -- A document resolved before date styles existed has no date
          -- text; its dates are written the way they were then.
          blockDates = fromMaybe (dateText MonthShort (reDates e)) (reDateText e)
        , blockWhere = reLocation e
        , blockUrl = reUrl e
        , blockText = resolvedText <$> reDescription e
        , blockBullets = map (resolvedText . rbText) (reBullets e)
        , blockRoll = case (reRoll e, reRollMore e) of
            ([], Nothing) -> Nothing
            (items, more) -> Just (rollLine items more)
        }

    reference r =
      ReferenceBlock
        { blockName = refName r
        , blockRole = case catMaybes [refTitle r, refOrganisation r] of
            [] -> Nothing
            parts -> Just (T.intercalate ", " parts)
        , blockRelationship = refRelationship r
        , blockWorkedOn =
            if null (refWorkedOn r)
              then Nothing
              else Just ("Worked together on " <> T.intercalate ", " (refWorkedOn r))
        , blockContact = catMaybes [refEmail r, refPhone r]
        }

-- A roll as one line: "Patriots Day (2016), Ted 2 (2015)". An undated
-- entry is its title alone. What the roll says about the entries it left
-- out comes last: "Patriots Day (2016), Ted 2 (2015), and 109 more".
rollLine :: [RollItem] -> Maybe Text -> Text
rollLine items more = T.intercalate ", " (map item items <> maybe [] pure more)
  where
    item i
      | T.null (riYears i) = riTitle i
      | otherwise = riTitle i <> " (" <> riYears i <> ")"

-- "Title, Organisation".
entryHeading :: Block -> Text
entryHeading = \case
  EntryBlock {blockTitle = title, blockOrganisation = organisation} ->
    title <> maybe "" (", " <>) organisation
  ReferenceBlock {blockName = name, blockRole = role} -> name <> maybe "" (", " <>) role
  _ -> ""

referenceRole :: Block -> Maybe Text
referenceRole = \case
  ReferenceBlock {blockRole = role} -> role
  _ -> Nothing

-- The contact lines and the address as one line.
contactLine :: Text -> Outline -> Text
contactLine separator o = T.intercalate separator (outContacts o <> [T.intercalate ", " (outAddress o) | not (null (outAddress o))])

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

-- A file name stem for a download: "harry-pray-iv-resume". Only ASCII
-- letters and digits survive, lower-cased, with single hyphens between
-- runs of them, so the name is safe in a Content-Disposition header and on
-- every file system.
fileStem :: Outline -> Text
fileStem o =
  T.intercalate "-" (filter (not . T.null) [slug (outName o), kind])
  where
    kind = case outKind o of
      Resume -> "resume"
      CoverLetter -> "cover-letter"
    slug =
      T.intercalate "-"
        . filter (not . T.null)
        . T.split (not . (\c -> isAscii c && isAlphaNum c))
        . T.toLower
