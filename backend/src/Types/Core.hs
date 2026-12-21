module Types.Core (
  YearMonth (..),
  yearOnly,
  inMonth,
  notBefore,
  RangeEnd (..),
  DateRange (..),
  EntryKind (..),
  Namespace (..),
  namespaceLabel,
  Tag (..),
  ReferenceStatus (..),
  Person (..),
  tagLabel,
  Register (..),
  Variant (..),
  Entry (..),
  Bullet (..),
  Paragraph (..),
  ContactLine (..),
  Identity (..),
  ItemRef (..),
  DocumentKind (..),
) where

import Data.Aeson (FromJSON, ToJSON)
import Data.OpenApi (ToSchema)
import Data.Text (Text)
import Data.Time (Day)
import qualified Data.Text as T
import GHC.Generics (Generic)

import Types.Id (Id)
import Types.Place (HomeDetail, Place)

-- A point on the calendar to the precision it is known: a month, or a year
-- when the month is not known (D44). The month, when present, is 1 to 12;
-- Domain.Decide refuses anything else. The derived ordering is by year,
-- then month, with a year-only point before every month of that year. It
-- is used for sorting only; whether one point comes before another is
-- notBefore.
data YearMonth = YearMonth
  { ymYear :: Int
  , ymMonth :: Maybe Int
  }
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

yearOnly :: Int -> YearMonth
yearOnly y = YearMonth y Nothing

inMonth :: Int -> Int -> YearMonth
inMonth y m = YearMonth y (Just m)

-- Whether the first point is not before the second. When either is a year
-- only, the years decide, so "May 2014 to 2014" is a valid range.
notBefore :: YearMonth -> YearMonth -> Bool
notBefore a b = case (ymMonth a, ymMonth b) of
  (Just ma, Just mb) -> (ymYear a, ma) >= (ymYear b, mb)
  _ -> ymYear a >= ymYear b

-- The end of a date range. Present sorts after every month.
data RangeEnd
  = Until YearMonth
  | Present
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- An undated entry is its own constructor. It is not a range with missing
-- fields.
data DateRange
  = Undated
  | Dated {rangeStart :: YearMonth, rangeEnd :: RangeEnd}
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- Closed set. Adding a kind is a change to this type, to the PureScript
-- mirror in Types.Core and to the specification.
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
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- Closed set of tag namespaces.
data Namespace
  = Role
  | Lang
  | Tool
  | Domain
  | Skill
  | Industry
  | Level
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

namespaceLabel :: Namespace -> Text
namespaceLabel = T.toLower . T.pack . show

-- tagGroup is the heading a skills section prints the tag under, such as
-- "Lighting control" (D51). A tag with no group prints on the line of
-- ungrouped skills. Tags stored before groups existed read as having none.
data Tag = Tag
  { tagId :: Id Tag
  , tagNamespace :: Namespace
  , tagValue :: Text
  , tagGroup :: Maybe Text
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- Whether a person has agreed to be a reference, and on what day they last
-- said so.
data ReferenceStatus
  = NotAsked
  | Agreed Day
  | Declined
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- Someone the user has worked with (D52). personEntries are the entries
-- the user worked on with them. personShareContact allows their email and
-- phone into published documents, which are what share links serve; with
-- it off, a reference prints with name, title, organisation and how the
-- user knows them, and no contact details.
data Person = Person
  { personId :: Id Person
  , personName :: Text
  , personRelationship :: Text
  , personTitle :: Maybe Text
  , personOrganisation :: Maybe Text
  , personEmail :: Maybe Text
  , personPhone :: Maybe Text
  , personNotes :: Text
  , personTags :: [Id Tag]
  , personEntries :: [Id Entry]
  , personReference :: ReferenceStatus
  , personShareContact :: Bool
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

tagLabel :: Tag -> Text
tagLabel t = namespaceLabel (tagNamespace t) <> ":" <> tagValue t

data Register = Register
  { registerId :: Id Register
  , registerName :: Text
  , registerIsDefault :: Bool
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- One text in one register.
data Variant = Variant
  { variantRegister :: Id Register
  , variantText :: Text
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- entryLocation is a location typed as free text. entryPlace is a
-- structured place; when it is present it is what documents print and
-- entryLocation is ignored (D55). Entries stored before places existed
-- read as having none.
data Entry = Entry
  { entryId :: Id Entry
  , entryKind :: EntryKind
  , entryTitle :: Text
  , entryOrganisation :: Maybe Text
  , entryLocation :: Maybe Text
  , entryPlace :: Maybe Place
  , entryUrl :: Maybe Text
  , entryDates :: DateRange
  , entryPriority :: Maybe Int
  , entryTags :: [Id Tag]
  , entryDescription :: [Variant]
  , entryBullets :: [Id Bullet]
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data Bullet = Bullet
  { bulletId :: Id Bullet
  , bulletEntry :: Id Entry
  , bulletTags :: [Id Tag]
  , bulletText :: [Variant]
  , bulletPriority :: Maybe Int
  , bulletPinned :: Bool
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data Paragraph = Paragraph
  { paragraphId :: Id Paragraph
  , paragraphLabel :: Text
  , paragraphTags :: [Id Tag]
  , paragraphText :: [Variant]
  , paragraphPriority :: Maybe Int
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ContactLine = ContactLine
  { contactLabel :: Text
  , contactValue :: Text
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- The person the documents are about. There is one Identity because there
-- is one user. A user id would attach here and to every event.
--
-- identityPlace is the user's own address and identityHome says how much
-- of it documents print (D56). With no identityHome nothing is printed.
data Identity = Identity
  { identityName :: Text
  , identityContacts :: [ContactLine]
  , identityPlace :: Maybe Place
  , identityHome :: Maybe HomeDetail
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ItemRef
  = EntryRef (Id Entry)
  | BulletRef (Id Bullet)
  | ParagraphRef (Id Paragraph)
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DocumentKind
  = Resume
  | CoverLetter
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)
