module Types.Events (
  DomainEvent (..),
  eventMeta,
  EventRecord (..),
) where

import Data.Aeson (FromJSON, ToJSON)
import Data.Int (Int64)
import Data.OpenApi (ToSchema)
import Data.Text (Text)
import Data.Time (UTCTime)
import Data.UUID (UUID)
import qualified Data.UUID as UUID
import GHC.Generics (Generic)

import Types.Compose
import Types.Core
import Types.Id (Id (..))
import Types.Import (SourceLink (..))
import Types.Json (RawJson)
import Types.Place (Place)
import Types.Work (Attribution, WorkDay (..))

-- Everything that can change the library. A command is a proposed event:
-- the client sends one of these, Domain.Decide accepts or refuses it against
-- the current library, and an accepted one is appended to the log unchanged.
-- Domain.Library.apply is the only code that changes the library.
--
-- A Saved event carries the whole new value of the record. It creates the
-- record when the id is new and replaces it otherwise.
data DomainEvent
  = IdentitySet Identity
  | TagCreated Tag
  | TagRenamed {eventTag :: Id Tag, eventValue :: Text}
  | TagMerged {eventFrom :: Id Tag, eventInto :: Id Tag}
  | TagDeleted (Id Tag)
  | RegisterSaved Register
  | RegisterDeleted (Id Register)
  | EntrySaved Entry
  | EntryDeleted (Id Entry)
  | BulletSaved Bullet
  | BulletDeleted (Id Bullet)
  | ParagraphSaved Paragraph
  | ParagraphDeleted (Id Paragraph)
  | ProfileSaved Profile
  | ProfileDeleted (Id Profile)
  | TargetSaved Target
  | TargetDeleted (Id Target)
  | MarkSet {eventProfile :: Id Profile, eventTarget :: Id Target, eventItem :: ItemRef, eventMark :: Maybe Mark}
  | LintConfigured [LintSetting]
  | SourceLinked SourceLink
  | SourceUnlinked (Id Entry)
  | RollSaved Roll
  | RollRemoved (Id Entry)
  | WorkDaySaved WorkDay
  | WorkDaysAttributed {eventDays :: [Id WorkDay], eventAttribution :: Attribution}
  | WorkDayDeleted (Id WorkDay)
  | TagsApplied {eventItems :: [ItemRef], eventAdd :: [Id Tag], eventRemove :: [Id Tag]}
  | TagsGrouped {eventTags :: [Id Tag], eventGroup :: Maybe Text}
  | PersonSaved Person
  | PersonDeleted (Id Person)
  | -- One place given to many entries at once (D72). The entries' free-text
    -- locations are left as they are.
    PlacesSet {eventEntries :: [Id Entry], eventPlace :: Place}
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- The event type name and the aggregate the event belongs to, as stored in
-- the type and aggregate_id columns. Events with no natural aggregate use
-- the nil UUID.
eventMeta :: DomainEvent -> (Text, UUID)
eventMeta = \case
  IdentitySet _ -> ("identity.set", UUID.nil)
  TagCreated t -> ("tag.created", unId (tagId t))
  TagRenamed {eventTag = t} -> ("tag.renamed", unId t)
  TagMerged {eventFrom = t} -> ("tag.merged", unId t)
  TagDeleted t -> ("tag.deleted", unId t)
  RegisterSaved r -> ("register.saved", unId (registerId r))
  RegisterDeleted r -> ("register.deleted", unId r)
  EntrySaved e -> ("entry.saved", unId (entryId e))
  EntryDeleted e -> ("entry.deleted", unId e)
  BulletSaved b -> ("bullet.saved", unId (bulletId b))
  BulletDeleted b -> ("bullet.deleted", unId b)
  ParagraphSaved p -> ("paragraph.saved", unId (paragraphId p))
  ParagraphDeleted p -> ("paragraph.deleted", unId p)
  ProfileSaved p -> ("profile.saved", unId (profileId p))
  ProfileDeleted p -> ("profile.deleted", unId p)
  TargetSaved t -> ("target.saved", unId (targetId t))
  TargetDeleted t -> ("target.deleted", unId t)
  MarkSet {eventProfile = p} -> ("mark.set", unId p)
  LintConfigured _ -> ("lint.configured", UUID.nil)
  SourceLinked l -> ("source.linked", unId (linkEntry l))
  SourceUnlinked e -> ("source.unlinked", unId e)
  RollSaved r -> ("roll.saved", unId (rollEntry r))
  RollRemoved e -> ("roll.removed", unId e)
  WorkDaySaved d -> ("workday.saved", unId (workDayId d))
  WorkDaysAttributed {} -> ("workdays.attributed", UUID.nil)
  WorkDayDeleted d -> ("workday.deleted", unId d)
  TagsApplied {} -> ("tags.applied", UUID.nil)
  PlacesSet {} -> ("places.set", UUID.nil)
  TagsGrouped {} -> ("tags.grouped", UUID.nil)
  PersonSaved p -> ("person.saved", unId (personId p))
  PersonDeleted p -> ("person.deleted", unId p)

-- One row of the log as the history view shows it.
data EventRecord = EventRecord
  { recordSeq :: Int64
  , recordType :: Text
  , recordAggregate :: UUID
  , recordPayload :: RawJson
  , recordAt :: UTCTime
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)
