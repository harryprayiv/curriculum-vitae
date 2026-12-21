module Types.Events where

import Data.Maybe (Maybe)
import Foreign (Foreign)
import Types.Compose (LintSetting, Mark, Profile, Roll, Target)
import Types.Core
import Types.Place (Place)
import Types.Work (Attribution, WorkDay)
import Types.Wire (taggedRecord, taggedWith)
import Yoga.JSON (class WriteForeign)

-- The commands the frontend sends. A command is a proposed event: the
-- backend accepts or refuses it against the current library. The frontend
-- never applies one itself; it reads the library again after sending.
--
-- SourceLinked exists on the backend and is only ever produced by an import
-- decision, so it has no constructor here.
data Command
  = IdentitySet Identity
  | TagCreated Tag
  | TagRenamed { eventTag :: Id TagT, eventValue :: String }
  | TagMerged { eventFrom :: Id TagT, eventInto :: Id TagT }
  | TagDeleted (Id TagT)
  | RegisterSaved Register
  | RegisterDeleted (Id RegisterT)
  | EntrySaved Entry
  | EntryDeleted (Id EntryT)
  | BulletSaved Bullet
  | BulletDeleted (Id BulletT)
  | ParagraphSaved Paragraph
  | ParagraphDeleted (Id ParagraphT)
  | ProfileSaved Profile
  | ProfileDeleted (Id ProfileT)
  | TargetSaved Target
  | TargetDeleted (Id TargetT)
  | MarkSet { eventProfile :: Id ProfileT, eventTarget :: Id TargetT, eventItem :: ItemRef, eventMark :: Maybe Mark }
  | LintConfigured (Array LintSetting)
  | SourceUnlinked (Id EntryT)
  | RollSaved Roll
  | RollRemoved (Id EntryT)
  | WorkDaySaved WorkDay
  | WorkDaysAttributed { eventDays :: Array (Id WorkDayT), eventAttribution :: Attribution }
  | WorkDayDeleted (Id WorkDayT)
  | TagsApplied { eventItems :: Array ItemRef, eventAdd :: Array (Id TagT), eventRemove :: Array (Id TagT) }
  | PlacesSet { eventEntries :: Array (Id EntryT), eventPlace :: Place }
  | TagsGrouped { eventTags :: Array (Id TagT), eventGroup :: Maybe String }
  | PersonSaved Person
  | PersonDeleted (Id PersonT)

instance WriteForeign Command where
  writeImpl = case _ of
    IdentitySet i -> taggedWith "IdentitySet" i
    TagCreated t -> taggedWith "TagCreated" t
    TagRenamed r -> taggedRecord "TagRenamed" r
    TagMerged r -> taggedRecord "TagMerged" r
    TagDeleted t -> taggedWith "TagDeleted" t
    RegisterSaved r -> taggedWith "RegisterSaved" r
    RegisterDeleted r -> taggedWith "RegisterDeleted" r
    EntrySaved e -> taggedWith "EntrySaved" e
    EntryDeleted e -> taggedWith "EntryDeleted" e
    BulletSaved b -> taggedWith "BulletSaved" b
    BulletDeleted b -> taggedWith "BulletDeleted" b
    ParagraphSaved p -> taggedWith "ParagraphSaved" p
    ParagraphDeleted p -> taggedWith "ParagraphDeleted" p
    ProfileSaved p -> taggedWith "ProfileSaved" p
    ProfileDeleted p -> taggedWith "ProfileDeleted" p
    TargetSaved t -> taggedWith "TargetSaved" t
    TargetDeleted t -> taggedWith "TargetDeleted" t
    MarkSet r -> taggedRecord "MarkSet" r
    LintConfigured settings -> taggedWith "LintConfigured" settings
    SourceUnlinked e -> taggedWith "SourceUnlinked" e
    RollSaved r -> taggedWith "RollSaved" r
    RollRemoved e -> taggedWith "RollRemoved" e
    WorkDaySaved d -> taggedWith "WorkDaySaved" d
    WorkDaysAttributed r -> taggedRecord "WorkDaysAttributed" r
    WorkDayDeleted d -> taggedWith "WorkDayDeleted" d
    TagsApplied r -> taggedRecord "TagsApplied" r
    PlacesSet r -> taggedRecord "PlacesSet" r
    TagsGrouped r -> taggedRecord "TagsGrouped" r
    PersonSaved p -> taggedWith "PersonSaved" p
    PersonDeleted p -> taggedWith "PersonDeleted" p

-- One row of the log as the history view shows it. The payload is shown as
-- JSON and not interpreted.
type EventRecord =
  { recordSeq :: Int
  , recordType :: String
  , recordAggregate :: String
  , recordPayload :: Foreign
  , recordAt :: String
  }
