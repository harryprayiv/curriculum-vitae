module Types.Compose where

import Prelude

import Data.Maybe (Maybe)
import Data.Tuple (Tuple(..))
import Types.Core (BulletT, DateRange, DocumentKind, EntryKind, EntryT, Id, Identity, ItemRef, Namespace, ParagraphT, PersonT, ProfileT, RegisterT, SectionT, TagT, TargetT)
import Types.Place (Place)
import Types.Style (Style, StyleSheet)
import Types.Wire (contents, readEnum, tagOf, tagged, taggedRecord, taggedWith, unknownTag)
import Yoga.JSON (class ReadForeign, class WriteForeign, readImpl, writeImpl)

-- The mirror of the backend's Types.Compose.

-- A boolean expression over the tags of one item. The backend's
-- Domain.Query gives its meaning; the frontend only builds and shows it.
data Query
  = QTrue
  | QTag (Id TagT)
  | QNamespace Namespace
  | QAnd (Array Query)
  | QOr (Array Query)
  | QNot Query

derive instance Eq Query

instance ReadForeign Query where
  readImpl f = tagOf f >>= case _ of
    "QTrue" -> pure QTrue
    "QTag" -> QTag <$> contents f
    "QNamespace" -> QNamespace <$> contents f
    "QAnd" -> QAnd <$> contents f
    "QOr" -> QOr <$> contents f
    "QNot" -> QNot <$> contents f
    other -> unknownTag "Query" other

instance WriteForeign Query where
  writeImpl = case _ of
    QTrue -> tagged "QTrue"
    QTag t -> taggedWith "QTag" t
    QNamespace n -> taggedWith "QNamespace" n
    QAnd qs -> taggedWith "QAnd" qs
    QOr qs -> taggedWith "QOr" qs
    QNot q -> taggedWith "QNot" q

-- What a section is made of. A skills section prints tags of the given
-- namespaces; with skillsEvidenced, only those something in the document
-- carries. A references section prints people who agreed to be references.
data Binding
  = BindEntries (Array EntryKind)
  | BindParagraphs
  | BindSkills { skillsNamespaces :: Array Namespace, skillsEvidenced :: Boolean }
  | BindReferences

derive instance Eq Binding

instance ReadForeign Binding where
  readImpl f = tagOf f >>= case _ of
    "BindEntries" -> BindEntries <$> contents f
    "BindParagraphs" -> pure BindParagraphs
    "BindSkills" -> BindSkills <$> readImpl f
    "BindReferences" -> pure BindReferences
    other -> unknownTag "Binding" other

instance WriteForeign Binding where
  writeImpl = case _ of
    BindEntries kinds -> taggedWith "BindEntries" kinds
    BindParagraphs -> tagged "BindParagraphs"
    BindSkills r -> taggedRecord "BindSkills" r
    BindReferences -> tagged "BindReferences"

-- What a list says about the items it had no room for: the words printed
-- after the count, as in "and 109 more". A list with no Overflow says
-- nothing.
type Overflow = { overflowWords :: String }

-- sectionOverflow applies to sections of entries and of skills.
type Section =
  { sectionId :: Id SectionT
  , sectionHeading :: String
  , sectionBinding :: Binding
  , sectionQuery :: Query
  , sectionMaxEntries :: Int
  , sectionMaxBullets :: Int
  , sectionOverflow :: Maybe Overflow
  }

-- How a roll orders the entries it lists.
data RollOrder = NewestFirst | MostDaysFirst

derive instance Eq RollOrder

rollOrderName :: RollOrder -> String
rollOrderName = case _ of
  NewestFirst -> "NewestFirst"
  MostDaysFirst -> "MostDaysFirst"

instance ReadForeign RollOrder where
  readImpl = readEnum "RollOrder" [ Tuple "NewestFirst" NewestFirst, Tuple "MostDaysFirst" MostDaysFirst ]

instance WriteForeign RollOrder where
  writeImpl = writeImpl <<< rollOrderName

-- A list of other entries printed under one entry, such as the credits
-- behind a job. The backend decides which entries it lists in a document.
type Roll =
  { rollEntry :: Id EntryT
  , rollKinds :: Array EntryKind
  , rollQuery :: Query
  , rollOrder :: RollOrder
  , rollMax :: Int
  , rollMinDays :: Int
  , rollPins :: Array (Id EntryT)
  , rollExclusions :: Array (Id EntryT)
  , rollOverflow :: Maybe Overflow
  -- Just true prints the listed entries by title alone, with no years.
  , rollHideYears :: Maybe Boolean
  }

type Profile =
  { profileId :: Id ProfileT
  , profileName :: String
  , profileDocument :: DocumentKind
  , profileTemplate :: String
  , profileSections :: Array Section
  , profileStyle :: Maybe Style
  }

type Weight = { weightTag :: Id TagT, weightValue :: Int }

type Target =
  { targetId :: Id TargetT
  , targetName :: String
  , targetWeights :: Array Weight
  , targetRegister :: Id RegisterT
  , targetFallback :: Array (Id RegisterT)
  }

data Mark = Pinned | Excluded

derive instance Eq Mark

instance ReadForeign Mark where
  readImpl = readEnum "Mark" [ Tuple "Pinned" Pinned, Tuple "Excluded" Excluded ]

instance WriteForeign Mark where
  writeImpl = case _ of
    Pinned -> writeImpl "Pinned"
    Excluded -> writeImpl "Excluded"

type ItemMark = { markItem :: ItemRef, markState :: Mark }

type Selection =
  { selectionProfile :: Id ProfileT
  , selectionTarget :: Id TargetT
  , selectionMarks :: Array ItemMark
  }

type RenderOverride = { overrideOrder :: Array (Id SectionT), overrideDisabled :: Array (Id SectionT) }

emptyOverride :: RenderOverride
emptyOverride = { overrideOrder: [], overrideDisabled: [] }

-- Who one document is addressed to. Item texts refer to it through the
-- placeholders {company}, {role} and {contact}, which the backend fills.
-- recipientDate is YYYY-MM-DD, the same text the backend's Day uses.
type Recipient =
  { recipientCompany :: String
  , recipientRole :: String
  , recipientContact :: Maybe String
  , recipientDate :: String
  , recipientAddress :: Maybe Place
  }

type Draft =
  { draftProfile :: Id ProfileT
  , draftTarget :: Id TargetT
  , draftOverride :: RenderOverride
  , draftRecipient :: Maybe Recipient
  }

data LintRule
  = MaxLength Int
  | StartsWithVerb (Array String)
  | NoFirstPerson
  | BannedWords (Array String)

derive instance Eq LintRule

instance ReadForeign LintRule where
  readImpl f = tagOf f >>= case _ of
    "MaxLength" -> MaxLength <$> contents f
    "StartsWithVerb" -> StartsWithVerb <$> contents f
    "NoFirstPerson" -> pure NoFirstPerson
    "BannedWords" -> BannedWords <$> contents f
    other -> unknownTag "LintRule" other

instance WriteForeign LintRule where
  writeImpl = case _ of
    MaxLength n -> taggedWith "MaxLength" n
    StartsWithVerb verbs -> taggedWith "StartsWithVerb" verbs
    NoFirstPerson -> tagged "NoFirstPerson"
    BannedWords ws -> taggedWith "BannedWords" ws

data LintScope = LintDescriptions | LintBullets | LintParagraphs

derive instance Eq LintScope

lintScopes :: Array LintScope
lintScopes = [ LintDescriptions, LintBullets, LintParagraphs ]

lintScopeName :: LintScope -> String
lintScopeName = case _ of
  LintDescriptions -> "LintDescriptions"
  LintBullets -> "LintBullets"
  LintParagraphs -> "LintParagraphs"

instance ReadForeign LintScope where
  readImpl = readEnum "LintScope" (lintScopes <#> \s -> Tuple (lintScopeName s) s)

instance WriteForeign LintScope where
  writeImpl = writeImpl <<< lintScopeName

type LintSetting = { lintRule :: LintRule, lintScopes :: Array LintScope }

type LintWarning =
  { lintItem :: ItemRef
  , lintRegister :: Id RegisterT
  , lintViolated :: LintRule
  , lintMessage :: String
  }

type Template =
  { templateId :: String
  , templateName :: String
  , templateAtsSafe :: Boolean
  , templateDocuments :: Array DocumentKind
  , templateTypst :: String
  , templateLayout :: String
  }

type ResolvedText = { resolvedText :: String, resolvedRegister :: Id RegisterT }

type ResolvedBullet = { rbId :: Id BulletT, rbText :: ResolvedText, rbScore :: Int, rbPinned :: Boolean }

-- One entry as a roll prints it. riYears is already formatted by the
-- backend: "2016", "2019–2020", or empty when undated.
type RollItem = { riEntry :: Id EntryT, riTitle :: String, riYears :: String, riDays :: Int }

type ResolvedEntry =
  { reId :: Id EntryT
  , reKind :: EntryKind
  , reTitle :: String
  , reOrganisation :: Maybe String
  , reLocation :: Maybe String
  , reUrl :: Maybe String
  , reDates :: DateRange
  , reDateText :: Maybe String
  , reDescription :: Maybe ResolvedText
  , reBullets :: Array ResolvedBullet
  , reRoll :: Array RollItem
  , reRollMore :: Maybe String
  , reScore :: Int
  , rePinned :: Boolean
  }

type ResolvedParagraph = { rpId :: Id ParagraphT, rpText :: ResolvedText, rpScore :: Int, rpPinned :: Boolean }

type ResolvedSkill = { skTag :: Id TagT, skName :: String, skEvidence :: Int, skWeight :: Int }

-- One printed line of a skills section, under its group when it has one.
type SkillLine = { slGroup :: Maybe String, slSkills :: Array ResolvedSkill }

-- Email and phone are present only when the person allows them.
type ResolvedReference =
  { refPerson :: Id PersonT
  , refName :: String
  , refRelationship :: String
  , refTitle :: Maybe String
  , refOrganisation :: Maybe String
  , refEmail :: Maybe String
  , refPhone :: Maybe String
  , refWorkedOn :: Array String
  }

data SectionBody
  = EntriesBody (Array ResolvedEntry)
  | ParagraphsBody (Array ResolvedParagraph)
  | SkillsBody (Array SkillLine)
  | ReferencesBody (Array ResolvedReference)

instance ReadForeign SectionBody where
  readImpl f = tagOf f >>= case _ of
    "EntriesBody" -> EntriesBody <$> contents f
    "ParagraphsBody" -> ParagraphsBody <$> contents f
    "SkillsBody" -> SkillsBody <$> contents f
    "ReferencesBody" -> ReferencesBody <$> contents f
    other -> unknownTag "SectionBody" other

-- rsMore is the section's line about the items it left out: "and 12 more".
type ResolvedSection = { rsId :: Id SectionT, rsHeading :: String, rsBody :: SectionBody, rsMore :: Maybe String }

data ResolveWarning
  = PinsExceedEntryLimit { warnSection :: Id SectionT, warnPinned :: Int, warnLimit :: Int }
  | PinsExceedBulletLimit { warnSection :: Id SectionT, warnEntry :: Id EntryT, warnPinned :: Int, warnLimit :: Int }
  | IneffectivePin { warnItem :: ItemRef }
  | RepeatedEntry { warnEntry :: Id EntryT, warnSections :: Array (Id SectionT) }
  | PinsExceedRollLimit { warnEntry :: Id EntryT, warnPinned :: Int, warnLimit :: Int }
  | UnfilledPlaceholder { warnItem :: ItemRef, warnPlaceholder :: String }
  | UnknownPlaceholder { warnItem :: ItemRef, warnPlaceholder :: String }

instance ReadForeign ResolveWarning where
  readImpl f = tagOf f >>= case _ of
    "PinsExceedEntryLimit" -> PinsExceedEntryLimit <$> readImpl f
    "PinsExceedBulletLimit" -> PinsExceedBulletLimit <$> readImpl f
    "IneffectivePin" -> IneffectivePin <$> readImpl f
    "RepeatedEntry" -> RepeatedEntry <$> readImpl f
    "PinsExceedRollLimit" -> PinsExceedRollLimit <$> readImpl f
    "UnfilledPlaceholder" -> UnfilledPlaceholder <$> readImpl f
    "UnknownPlaceholder" -> UnknownPlaceholder <$> readImpl f
    other -> unknownTag "ResolveWarning" other

-- The output of resolution: the one contract between the backend resolver,
-- this preview and the Typst renderer. The specification's ResolvedResume
-- is this type with rdKind = Resume.
type ResolvedDocument =
  { rdKind :: DocumentKind
  , rdProfile :: Id ProfileT
  , rdTarget :: Id TargetT
  , rdTemplate :: String
  , rdPosition :: Int
  , rdIdentity :: Identity
  , rdRecipient :: Maybe Recipient
  , rdStyle :: Maybe StyleSheet
  , rdAddress :: Maybe (Array String)
  , rdRecipientAddress :: Maybe (Array String)
  , rdSections :: Array ResolvedSection
  , rdWarnings :: Array ResolveWarning
  , rdLint :: Array LintWarning
  }
