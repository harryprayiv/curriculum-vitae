module Types.Compose (
  Query (..),
  Binding (..),
  Overflow (..),
  Section (..),
  RollOrder (..),
  Roll (..),
  Profile (..),
  Weight (..),
  Target (..),
  Mark (..),
  ItemMark (..),
  Selection (..),
  RenderOverride (..),
  emptyOverride,
  Recipient (..),
  Draft (..),
  LintRule (..),
  LintScope (..),
  LintSetting (..),
  LintWarning (..),
  Template (..),
  ResolvedText (..),
  ResolvedBullet (..),
  ResolvedSkill (..),
  SkillLine (..),
  ResolvedReference (..),
  RollItem (..),
  ResolvedEntry (..),
  ResolvedParagraph (..),
  SectionBody (..),
  ResolvedSection (..),
  ResolveWarning (..),
  ResolvedDocument (..),
) where

import Data.Aeson (FromJSON, ToJSON)
import Data.Int (Int64)
import Data.OpenApi (ToSchema)
import Data.Text (Text)
import Data.Time (Day)
import GHC.Generics (Generic)

import Types.Core
import Types.Id (Id)
import Types.Place (Place)
import Types.Style (Style, StyleSheet)

-- A boolean expression over the tags of one item. Domain.Query gives its
-- meaning. The frontend edits the same tree.
data Query
  = QTrue
  | QTag (Id Tag)
  | QNamespace Namespace
  | QAnd [Query]
  | QOr [Query]
  | QNot Query
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- What a section is made of. BindSkills prints tags of the given
-- namespaces (D50); with skillsEvidenced only those carried by an entry or
-- bullet in the document. BindReferences prints people who agreed to be
-- references (D52).
data Binding
  = BindEntries [EntryKind]
  | BindParagraphs
  | BindSkills {skillsNamespaces :: [Namespace], skillsEvidenced :: Bool}
  | BindReferences
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- What a list says about the items it had no room for (D69).
-- overflowWords are the words printed after the count: with "more" a list
-- cut from 112 items to 3 ends "and 109 more"; with "more credits" it
-- ends "and 109 more credits". A list with no Overflow says nothing about
-- what it left out, which is how every list behaved before overflow
-- existed.
newtype Overflow = Overflow
  { overflowWords :: Text
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- sectionOverflow applies to sections of entries and of skills. Sections
-- of paragraphs and of references ignore it.
data Section = Section
  { sectionId :: Id Section
  , sectionHeading :: Text
  , sectionBinding :: Binding
  , sectionQuery :: Query
  , sectionMaxEntries :: Int
  , sectionMaxBullets :: Int
  , sectionOverflow :: Maybe Overflow
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- How the entries a roll lists are ordered: by recency as sections order
-- entries, or by days worked, most first, then by recency.
data RollOrder
  = NewestFirst
  | MostDaysFirst
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- A list of other entries printed under one entry, as the credits behind a
-- job (D45). The entries listed are those of rollKinds whose tags satisfy
-- rollQuery and that have at least rollMinDays work days, plus rollPins,
-- minus rollExclusions and the entry itself, at most rollMax of them.
-- Pins ignore the query and the day minimum.
data Roll = Roll
  { rollEntry :: Id Entry
  , rollKinds :: [EntryKind]
  , rollQuery :: Query
  , rollOrder :: RollOrder
  , rollMax :: Int
  , rollMinDays :: Int
  , rollPins :: [Id Entry]
  , rollExclusions :: [Id Entry]
  , rollOverflow :: Maybe Overflow
  , rollHideYears :: Maybe Bool
  -- ^ Just True prints the listed entries by title alone, with no years
  -- (D82). Absent in rolls saved before version 2.3, which print years.
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- profileStyle is paper, density, accent colour, fonts and how places and
-- dates are written (D57). A profile with none prints with defaultStyle.
data Profile = Profile
  { profileId :: Id Profile
  , profileName :: Text
  , profileDocument :: DocumentKind
  , profileTemplate :: Text
  , profileSections :: [Section]
  , profileStyle :: Maybe Style
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data Weight = Weight
  { weightTag :: Id Tag
  , weightValue :: Int
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data Target = Target
  { targetId :: Id Target
  , targetName :: Text
  , targetWeights :: [Weight]
  , targetRegister :: Id Register
  , targetFallback :: [Id Register]
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data Mark
  = Pinned
  | Excluded
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ItemMark = ItemMark
  { markItem :: ItemRef
  , markState :: Mark
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- The pins and exclusions of one Profile and Target pair.
data Selection = Selection
  { selectionProfile :: Id Profile
  , selectionTarget :: Id Target
  , selectionMarks :: [ItemMark]
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- Per draft. Sections named in overrideOrder come first, in that order; the
-- rest follow in Profile order. Sections in overrideDisabled are left out.
data RenderOverride = RenderOverride
  { overrideOrder :: [Id Section]
  , overrideDisabled :: [Id Section]
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

emptyOverride :: RenderOverride
emptyOverride = RenderOverride [] []

-- Who one document is addressed to. It belongs to the draft, not to the
-- library: the same Profile and Target are reused for every application,
-- and the recipient is what changes between them. Item texts refer to it
-- through the placeholders {company}, {role} and {contact}, which the
-- resolver fills. recipientDate is the date printed on a letter. It is
-- entered, never read from a clock, so resolution stays deterministic.
data Recipient = Recipient
  { recipientCompany :: Text
  , recipientRole :: Text
  , recipientContact :: Maybe Text
  , recipientDate :: Day
  , recipientAddress :: Maybe Place
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- What the composer sends. Pins and exclusions are not part of the draft:
-- they are stored per Profile and Target pair and read from the library.
data Draft = Draft
  { draftProfile :: Id Profile
  , draftTarget :: Id Target
  , draftOverride :: RenderOverride
  , draftRecipient :: Maybe Recipient
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- Closed set of lint rules. The numbers and word lists are data.
data LintRule
  = MaxLength Int
  | StartsWithVerb [Text]
  | NoFirstPerson
  | BannedWords [Text]
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data LintScope
  = LintDescriptions
  | LintBullets
  | LintParagraphs
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data LintSetting = LintSetting
  { lintRule :: LintRule
  , lintScopes :: [LintScope]
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data LintWarning = LintWarning
  { lintItem :: ItemRef
  , lintRegister :: Id Register
  , lintViolated :: LintRule
  , lintMessage :: Text
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- Templates are data read from templates.json in the template directory.
-- templateTypst is the directory holding main.typ; templateLayout names the
-- matching Deku layout.
data Template = Template
  { templateId :: Text
  , templateName :: Text
  , templateAtsSafe :: Bool
  , templateDocuments :: [DocumentKind]
  , templateTypst :: Text
  , templateLayout :: Text
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ResolvedText = ResolvedText
  { resolvedText :: Text
  , resolvedRegister :: Id Register
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ResolvedBullet = ResolvedBullet
  { rbId :: Id Bullet
  , rbText :: ResolvedText
  , rbScore :: Int
  , rbPinned :: Bool
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- One entry as a roll prints it. riYears is "2016", "2019-2020" with an
-- en dash, "2024-" with an en dash for an open range, or empty when
-- undated; riDays is the number of work days that count toward it.
data RollItem = RollItem
  { riEntry :: Id Entry
  , riTitle :: Text
  , riYears :: Text
  , riDays :: Int
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- reRollMore is what the roll says about the entries it had no room for:
-- "and 109 more". Renderers print it after the roll's last entry.
--
-- reDateText is reDates written in the profile's date style, and
-- reLocation is the entry's place written to the profile's place detail.
-- Renderers print both as given. reDateText is absent in documents
-- resolved before date styles existed; a renderer then writes reDates
-- itself, as "Mar 2020 to Present".
data ResolvedEntry = ResolvedEntry
  { reId :: Id Entry
  , reKind :: EntryKind
  , reTitle :: Text
  , reOrganisation :: Maybe Text
  , reLocation :: Maybe Text
  , reUrl :: Maybe Text
  , reDates :: DateRange
  , reDateText :: Maybe Text
  , reDescription :: Maybe ResolvedText
  , reBullets :: [ResolvedBullet]
  , reRoll :: [RollItem]
  , reRollMore :: Maybe Text
  , reScore :: Int
  , rePinned :: Bool
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ResolvedParagraph = ResolvedParagraph
  { rpId :: Id Paragraph
  , rpText :: ResolvedText
  , rpScore :: Int
  , rpPinned :: Bool
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- One skill as a skills section prints it. skEvidence is how many entries
-- in the document carry the tag, on the entry or on one of its printed
-- bullets; skWeight is the Target's weight for it.
data ResolvedSkill = ResolvedSkill
  { skTag :: Id Tag
  , skName :: Text
  , skEvidence :: Int
  , skWeight :: Int
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- One printed line of a skills section: "Lighting control: grandMA3, ETC
-- Eos", or the ungrouped skills with no heading.
data SkillLine = SkillLine
  { slGroup :: Maybe Text
  , slSkills :: [ResolvedSkill]
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- One reference as a document prints it. Email and phone are present only
-- when the person allows their contact details to be published.
-- refWorkedOn holds the titles of entries in this document the user worked
-- on with them, in document order.
data ResolvedReference = ResolvedReference
  { refPerson :: Id Person
  , refName :: Text
  , refRelationship :: Text
  , refTitle :: Maybe Text
  , refOrganisation :: Maybe Text
  , refEmail :: Maybe Text
  , refPhone :: Maybe Text
  , refWorkedOn :: [Text]
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SectionBody
  = EntriesBody [ResolvedEntry]
  | ParagraphsBody [ResolvedParagraph]
  | SkillsBody [SkillLine]
  | ReferencesBody [ResolvedReference]
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- rsMore is what the section says about the items it had no room for,
-- as the text to print: "and 12 more". It is absent when the section has
-- no overflow setting or left nothing out.
data ResolvedSection = ResolvedSection
  { rsId :: Id Section
  , rsHeading :: Text
  , rsBody :: SectionBody
  , rsMore :: Maybe Text
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ResolveWarning
  = PinsExceedEntryLimit {warnSection :: Id Section, warnPinned :: Int, warnLimit :: Int}
  | PinsExceedBulletLimit {warnSection :: Id Section, warnEntry :: Id Entry, warnPinned :: Int, warnLimit :: Int}
  | IneffectivePin {warnItem :: ItemRef}
  | RepeatedEntry {warnEntry :: Id Entry, warnSections :: [Id Section]}
  | PinsExceedRollLimit {warnEntry :: Id Entry, warnPinned :: Int, warnLimit :: Int}
  | UnfilledPlaceholder {warnItem :: ItemRef, warnPlaceholder :: Text}
  | UnknownPlaceholder {warnItem :: ItemRef, warnPlaceholder :: Text}
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- The output of resolution and the one contract between the resolver, the
-- Deku preview and the Typst renderer. The specification calls the resume
-- case ResolvedResume; a cover letter is the same type with
-- rdKind = CoverLetter.
--
-- rdStyle is the profile's style worked out to values (D58). rdAddress is
-- the user's own address as the lines to print, empty when it is hidden.
-- rdRecipientAddress is the recipient's postal address as lines. All
-- three are absent in documents resolved before they existed, and a
-- renderer then uses defaultSheet and prints no address.
data ResolvedDocument = ResolvedDocument
  { rdKind :: DocumentKind
  , rdProfile :: Id Profile
  , rdTarget :: Id Target
  , rdTemplate :: Text
  , rdPosition :: Int64
  , rdIdentity :: Identity
  , rdRecipient :: Maybe Recipient
  , rdStyle :: Maybe StyleSheet
  , rdAddress :: Maybe [Text]
  , rdRecipientAddress :: Maybe [Text]
  , rdSections :: [ResolvedSection]
  , rdWarnings :: [ResolveWarning]
  , rdLint :: [LintWarning]
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)
