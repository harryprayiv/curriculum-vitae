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
import qualified Data.Text as T
import GHC.Generics (Generic)

import Types.Id (Id)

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

data Tag = Tag
  { tagId :: Id Tag
  , tagNamespace :: Namespace
  , tagValue :: Text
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

data Entry = Entry
  { entryId :: Id Entry
  , entryKind :: EntryKind
  , entryTitle :: Text
  , entryOrganisation :: Maybe Text
  , entryLocation :: Maybe Text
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
data Identity = Identity
  { identityName :: Text
  , identityContacts :: [ContactLine]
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
