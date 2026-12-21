module Types.Core where

import Prelude

import Data.Maybe (Maybe)
import Data.Tuple (Tuple(..))
import Types.Place (HomeDetail, Place)
import Types.Wire (contents, readEnum, tagOf, tagged, taggedRecord, taggedWith, unknownTag)
import Yoga.JSON (class ReadForeign, class WriteForeign, readImpl, writeImpl)

-- The hand-written mirror of the backend's Types.Core. Field names are the
-- backend's field names; the JSON shapes are described in Types.Wire.

-- An identifier is the UUID as a string. The parameter says what it
-- identifies and exists only for the type checker.
newtype Id :: Type -> Type
newtype Id a = Id String

derive instance Eq (Id a)
derive instance Ord (Id a)
derive newtype instance Show (Id a)
derive newtype instance ReadForeign (Id a)
derive newtype instance WriteForeign (Id a)

unId :: forall a. Id a -> String
unId (Id s) = s

-- A point on the calendar to the precision it is known: ymMonth is 1 to 12,
-- or Nothing for a year-only date such as an IMDb credit year.
type YearMonth = { ymYear :: Int, ymMonth :: Maybe Int }

data RangeEnd = Until YearMonth | Present

derive instance Eq RangeEnd

instance ReadForeign RangeEnd where
  readImpl f = tagOf f >>= case _ of
    "Until" -> Until <$> contents f
    "Present" -> pure Present
    other -> unknownTag "RangeEnd" other

instance WriteForeign RangeEnd where
  writeImpl = case _ of
    Until ym -> taggedWith "Until" ym
    Present -> tagged "Present"

data DateRange = Undated | Dated YearMonth RangeEnd

derive instance Eq DateRange

instance ReadForeign DateRange where
  readImpl f = tagOf f >>= case _ of
    "Undated" -> pure Undated
    "Dated" -> do
      r :: { rangeStart :: YearMonth, rangeEnd :: RangeEnd } <- readImpl f
      pure (Dated r.rangeStart r.rangeEnd)
    other -> unknownTag "DateRange" other

instance WriteForeign DateRange where
  writeImpl = case _ of
    Undated -> tagged "Undated"
    Dated start end -> taggedRecord "Dated" { rangeStart: start, rangeEnd: end }

data EntryKind
  = Employment
  | Education
  | Project
  | Credit
  | Award
  | Publication
  | Certification
  | Volunteer
  | SkillGroup
  | Summary

derive instance Eq EntryKind
derive instance Ord EntryKind

entryKinds :: Array EntryKind
entryKinds =
  [ Employment, Education, Project, Credit, Award, Publication, Certification, Volunteer, SkillGroup, Summary ]

entryKindName :: EntryKind -> String
entryKindName = case _ of
  Employment -> "Employment"
  Education -> "Education"
  Project -> "Project"
  Credit -> "Credit"
  Award -> "Award"
  Publication -> "Publication"
  Certification -> "Certification"
  Volunteer -> "Volunteer"
  SkillGroup -> "SkillGroup"
  Summary -> "Summary"

instance ReadForeign EntryKind where
  readImpl = readEnum "EntryKind" (entryKinds <#> \k -> Tuple (entryKindName k) k)

instance WriteForeign EntryKind where
  writeImpl = writeImpl <<< entryKindName

data Namespace = Role | Lang | Tool | Domain | Skill | Industry | Level

derive instance Eq Namespace
derive instance Ord Namespace

namespaces :: Array Namespace
namespaces = [ Role, Lang, Tool, Domain, Skill, Industry, Level ]

namespaceName :: Namespace -> String
namespaceName = case _ of
  Role -> "Role"
  Lang -> "Lang"
  Tool -> "Tool"
  Domain -> "Domain"
  Skill -> "Skill"
  Industry -> "Industry"
  Level -> "Level"

namespaceLabel :: Namespace -> String
namespaceLabel = case _ of
  Role -> "role"
  Lang -> "lang"
  Tool -> "tool"
  Domain -> "domain"
  Skill -> "skill"
  Industry -> "industry"
  Level -> "level"

instance ReadForeign Namespace where
  readImpl = readEnum "Namespace" (namespaces <#> \n -> Tuple (namespaceName n) n)

instance WriteForeign Namespace where
  writeImpl = writeImpl <<< namespaceName

-- tagGroup is the heading a skills section prints the tag under.
type Tag = { tagId :: Id TagT, tagNamespace :: Namespace, tagValue :: String, tagGroup :: Maybe String }

-- Whether a person agreed to be a reference; Agreed holds the day they
-- last said so, as YYYY-MM-DD.
data ReferenceStatus = NotAsked | Agreed String | Declined

derive instance Eq ReferenceStatus

instance ReadForeign ReferenceStatus where
  readImpl f = tagOf f >>= case _ of
    "NotAsked" -> pure NotAsked
    "Agreed" -> Agreed <$> contents f
    "Declined" -> pure Declined
    other -> unknownTag "ReferenceStatus" other

instance WriteForeign ReferenceStatus where
  writeImpl = case _ of
    NotAsked -> tagged "NotAsked"
    Agreed day -> taggedWith "Agreed" day
    Declined -> tagged "Declined"

-- Someone the user has worked with. personShareContact lets their email
-- and phone into published documents and share links.
type Person =
  { personId :: Id PersonT
  , personName :: String
  , personRelationship :: String
  , personTitle :: Maybe String
  , personOrganisation :: Maybe String
  , personEmail :: Maybe String
  , personPhone :: Maybe String
  , personNotes :: String
  , personTags :: Array (Id TagT)
  , personEntries :: Array (Id EntryT)
  , personReference :: ReferenceStatus
  , personShareContact :: Boolean
  }

tagLabel :: Tag -> String
tagLabel t = namespaceLabel t.tagNamespace <> ":" <> t.tagValue

type Register = { registerId :: Id RegisterT, registerName :: String, registerIsDefault :: Boolean }

type Variant = { variantRegister :: Id RegisterT, variantText :: String }

-- entryPlace is a structured place. When it is present it is what
-- documents print, and entryLocation, the free text, is ignored.
type Entry =
  { entryId :: Id EntryT
  , entryKind :: EntryKind
  , entryTitle :: String
  , entryOrganisation :: Maybe String
  , entryLocation :: Maybe String
  , entryPlace :: Maybe Place
  , entryUrl :: Maybe String
  , entryDates :: DateRange
  , entryPriority :: Maybe Int
  , entryTags :: Array (Id TagT)
  , entryDescription :: Array Variant
  , entryBullets :: Array (Id BulletT)
  }

type Bullet =
  { bulletId :: Id BulletT
  , bulletEntry :: Id EntryT
  , bulletTags :: Array (Id TagT)
  , bulletText :: Array Variant
  , bulletPriority :: Maybe Int
  , bulletPinned :: Boolean
  }

type Paragraph =
  { paragraphId :: Id ParagraphT
  , paragraphLabel :: String
  , paragraphTags :: Array (Id TagT)
  , paragraphText :: Array Variant
  , paragraphPriority :: Maybe Int
  }

type ContactLine = { contactLabel :: String, contactValue :: String }

-- identityPlace is the user's own address; identityHome says how much of
-- it documents print. With no identityHome nothing is printed.
type Identity =
  { identityName :: String
  , identityContacts :: Array ContactLine
  , identityPlace :: Maybe Place
  , identityHome :: Maybe HomeDetail
  }

-- What an Id identifies. These types have no values.
data TagT
data RegisterT
data EntryT
data BulletT
data ParagraphT
data SectionT
data ProfileT
data TargetT
data SnapshotT
data TokenT
data ApplicationT
data CandidateT
data RunT
data WorkDayT
data PersonT

data ItemRef
  = EntryRef (Id EntryT)
  | BulletRef (Id BulletT)
  | ParagraphRef (Id ParagraphT)

derive instance Eq ItemRef
derive instance Ord ItemRef

instance ReadForeign ItemRef where
  readImpl f = tagOf f >>= case _ of
    "EntryRef" -> EntryRef <$> contents f
    "BulletRef" -> BulletRef <$> contents f
    "ParagraphRef" -> ParagraphRef <$> contents f
    other -> unknownTag "ItemRef" other

instance WriteForeign ItemRef where
  writeImpl = case _ of
    EntryRef i -> taggedWith "EntryRef" i
    BulletRef i -> taggedWith "BulletRef" i
    ParagraphRef i -> taggedWith "ParagraphRef" i

data DocumentKind = Resume | CoverLetter

derive instance Eq DocumentKind

documentKindName :: DocumentKind -> String
documentKindName = case _ of
  Resume -> "Resume"
  CoverLetter -> "CoverLetter"

instance ReadForeign DocumentKind where
  readImpl = readEnum "DocumentKind" [ Tuple "Resume" Resume, Tuple "CoverLetter" CoverLetter ]

instance WriteForeign DocumentKind where
  writeImpl = writeImpl <<< documentKindName
