module Types.Compose (
  Query (..),
  Binding (..),
  Section (..),
  Profile (..),
  Weight (..),
  Target (..),
  Mark (..),
  ItemMark (..),
  Selection (..),
  RenderOverride (..),
  emptyOverride,
  Draft (..),
  LintRule (..),
  LintScope (..),
  LintSetting (..),
  LintWarning (..),
  Template (..),
  ResolvedText (..),
  ResolvedBullet (..),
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
import GHC.Generics (Generic)

import Types.Core
import Types.Id (Id)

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

data Binding
  = BindEntries [EntryKind]
  | BindParagraphs
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data Section = Section
  { sectionId :: Id Section
  , sectionHeading :: Text
  , sectionBinding :: Binding
  , sectionQuery :: Query
  , sectionMaxEntries :: Int
  , sectionMaxBullets :: Int
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data Profile = Profile
  { profileId :: Id Profile
  , profileName :: Text
  , profileDocument :: DocumentKind
  , profileTemplate :: Text
  , profileSections :: [Section]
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

-- What the composer sends. Pins and exclusions are not part of the draft:
-- they are stored per Profile and Target pair and read from the library.
data Draft = Draft
  { draftProfile :: Id Profile
  , draftTarget :: Id Target
  , draftOverride :: RenderOverride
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

data ResolvedEntry = ResolvedEntry
  { reId :: Id Entry
  , reKind :: EntryKind
  , reTitle :: Text
  , reOrganisation :: Maybe Text
  , reLocation :: Maybe Text
  , reUrl :: Maybe Text
  , reDates :: DateRange
  , reDescription :: Maybe ResolvedText
  , reBullets :: [ResolvedBullet]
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

data SectionBody
  = EntriesBody [ResolvedEntry]
  | ParagraphsBody [ResolvedParagraph]
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ResolvedSection = ResolvedSection
  { rsId :: Id Section
  , rsHeading :: Text
  , rsBody :: SectionBody
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ResolveWarning
  = PinsExceedEntryLimit {warnSection :: Id Section, warnPinned :: Int, warnLimit :: Int}
  | PinsExceedBulletLimit {warnSection :: Id Section, warnEntry :: Id Entry, warnPinned :: Int, warnLimit :: Int}
  | IneffectivePin {warnItem :: ItemRef}
  | RepeatedEntry {warnEntry :: Id Entry, warnSections :: [Id Section]}
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- The output of resolution and the one contract between the resolver, the
-- Deku preview and the Typst renderer. The specification calls the resume
-- case ResolvedResume; a cover letter is the same type with
-- rdKind = CoverLetter.
data ResolvedDocument = ResolvedDocument
  { rdKind :: DocumentKind
  , rdProfile :: Id Profile
  , rdTarget :: Id Target
  , rdTemplate :: Text
  , rdPosition :: Int64
  , rdIdentity :: Identity
  , rdSections :: [ResolvedSection]
  , rdWarnings :: [ResolveWarning]
  , rdLint :: [LintWarning]
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)
