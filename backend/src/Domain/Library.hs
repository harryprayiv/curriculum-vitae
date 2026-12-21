module Domain.Library (
  Library (..),
  emptyLibrary,
  apply,
  applyAll,
  defaultRegister,
  marksFor,
  tagUses,
  itemTags,
  allItemRefs,
  daysWorked,
  dayCounts,
) where

import qualified Data.List as List
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map

import Types.Compose
import Types.Core
import Types.Events
import Types.Id (Id)
import Types.Import (SourceLink (..))
import Types.Work (Attribution (..), DayCount (..), WorkDay (..))

-- The current state projection: the fold of every event in the log, in
-- order. It is held in memory and rebuilt by replay at startup. The log in
-- Postgres is the only durable copy of this data.
data Library = Library
  { libIdentity :: Identity
  , libTags :: Map (Id Tag) Tag
  , libRegisters :: Map (Id Register) Register
  , libEntries :: Map (Id Entry) Entry
  , libBullets :: Map (Id Bullet) Bullet
  , libParagraphs :: Map (Id Paragraph) Paragraph
  , libProfiles :: Map (Id Profile) Profile
  , libTargets :: Map (Id Target) Target
  , libMarks :: Map (Id Profile, Id Target) (Map ItemRef Mark)
  , libLint :: [LintSetting]
  , libLinks :: Map (Id Entry) SourceLink
  , libRolls :: Map (Id Entry) Roll
  , libWorkDays :: Map (Id WorkDay) WorkDay
  , libPeople :: Map (Id Person) Person
  }
  deriving stock (Eq, Show)

emptyLibrary :: Library
emptyLibrary =
  Library
    { libIdentity = Identity "" [] Nothing Nothing
    , libTags = Map.empty
    , libRegisters = Map.empty
    , libEntries = Map.empty
    , libBullets = Map.empty
    , libParagraphs = Map.empty
    , libProfiles = Map.empty
    , libTargets = Map.empty
    , libMarks = Map.empty
    , libLint = []
    , libLinks = Map.empty
    , libRolls = Map.empty
    , libWorkDays = Map.empty
    , libPeople = Map.empty
    }

defaultRegister :: Library -> Maybe Register
defaultRegister = List.find registerIsDefault . Map.elems . libRegisters

marksFor :: Id Profile -> Id Target -> Library -> Map ItemRef Mark
marksFor p t = Map.findWithDefault Map.empty (p, t) . libMarks

itemTags :: Library -> ItemRef -> [Id Tag]
itemTags lib = \case
  EntryRef i -> maybe [] entryTags (Map.lookup i (libEntries lib))
  BulletRef i -> maybe [] bulletTags (Map.lookup i (libBullets lib))
  ParagraphRef i -> maybe [] paragraphTags (Map.lookup i (libParagraphs lib))

allItemRefs :: Library -> [ItemRef]
allItemRefs lib =
  map EntryRef (Map.keys (libEntries lib))
    <> map BulletRef (Map.keys (libBullets lib))
    <> map ParagraphRef (Map.keys (libParagraphs lib))

-- The number of distinct dates that count toward each entry. An entry with
-- no such day is absent.
daysWorked :: Library -> Map (Id Entry) Int
daysWorked lib =
  Map.map (length . List.nub) $
    Map.fromListWith
      (<>)
      [ (e, [workDate d])
      | d <- Map.elems (libWorkDays lib)
      , CountsToward e <- [workAttribution d]
      ]

dayCounts :: Library -> [DayCount]
dayCounts = map (uncurry DayCount) . Map.toList . daysWorked

-- Every place a tag is referenced: items, people, Target weights, section
-- queries and roll queries. A tag with any use cannot be deleted, only
-- merged.
tagUses :: Id Tag -> Library -> Int
tagUses t lib =
  length (filter (elem t . itemTags lib) (allItemRefs lib))
    + length (filter (any ((== t) . weightTag) . targetWeights) (Map.elems (libTargets lib)))
    + length
      [ ()
      | p <- Map.elems (libProfiles lib)
      , s <- profileSections p
      , queryMentions t (sectionQuery s)
      ]
    + length (filter (queryMentions t . rollQuery) (Map.elems (libRolls lib)))
    + length (filter (elem t . personTags) (Map.elems (libPeople lib)))

queryMentions :: Id Tag -> Query -> Bool
queryMentions t = \case
  QTrue -> False
  QTag u -> u == t
  QNamespace _ -> False
  QAnd qs -> any (queryMentions t) qs
  QOr qs -> any (queryMentions t) qs
  QNot q -> queryMentions t q

applyAll :: [DomainEvent] -> Library -> Library
applyAll events lib = List.foldl' (flip apply) lib events

-- Total. apply trusts that the event was accepted by Domain.Decide against
-- the library it is applied to; replaying the log therefore never fails.
apply :: DomainEvent -> Library -> Library
apply event lib = case event of
  IdentitySet i -> lib {libIdentity = i}
  TagCreated t -> lib {libTags = Map.insert (tagId t) t (libTags lib)}
  TagRenamed {eventTag = t, eventValue = v} ->
    lib {libTags = Map.adjust (\tag -> tag {tagValue = v}) t (libTags lib)}
  TagMerged {eventFrom = from, eventInto = into} ->
    mergeTag from into lib
  TagDeleted t -> lib {libTags = Map.delete t (libTags lib)}
  RegisterSaved r -> lib {libRegisters = Map.insert (registerId r) r (libRegisters lib)}
  RegisterDeleted r -> lib {libRegisters = Map.delete r (libRegisters lib)}
  EntrySaved e -> lib {libEntries = Map.insert (entryId e) e (libEntries lib)}
  EntryDeleted e ->
    let bullets = maybe [] entryBullets (Map.lookup e (libEntries lib))
        gone = EntryRef e : map BulletRef bullets
        forget r = r {rollPins = filter (/= e) (rollPins r), rollExclusions = filter (/= e) (rollExclusions r)}
        release d
          | workAttribution d == CountsToward e = d {workAttribution = Unassigned}
          | otherwise = d
     in dropMarks gone $
          lib
            { libEntries = Map.delete e (libEntries lib)
            , libBullets = List.foldl' (flip Map.delete) (libBullets lib) bullets
            , libLinks = Map.delete e (libLinks lib)
            , libRolls = Map.map forget (Map.delete e (libRolls lib))
            , libWorkDays = Map.map release (libWorkDays lib)
            , libPeople = Map.map (\p -> p {personEntries = filter (/= e) (personEntries p)}) (libPeople lib)
            }
  BulletSaved b ->
    let isNew = Map.notMember (bulletId b) (libBullets lib)
        append entry
          | isNew = entry {entryBullets = entryBullets entry <> [bulletId b]}
          | otherwise = entry
     in lib
          { libBullets = Map.insert (bulletId b) b (libBullets lib)
          , libEntries = Map.adjust append (bulletEntry b) (libEntries lib)
          }
  BulletDeleted b ->
    let owner = bulletEntry <$> Map.lookup b (libBullets lib)
        remove entry = entry {entryBullets = filter (/= b) (entryBullets entry)}
     in dropMarks [BulletRef b] $
          lib
            { libBullets = Map.delete b (libBullets lib)
            , libEntries = maybe id (Map.adjust remove) owner (libEntries lib)
            }
  ParagraphSaved p -> lib {libParagraphs = Map.insert (paragraphId p) p (libParagraphs lib)}
  ParagraphDeleted p ->
    dropMarks [ParagraphRef p] lib {libParagraphs = Map.delete p (libParagraphs lib)}
  ProfileSaved p -> lib {libProfiles = Map.insert (profileId p) p (libProfiles lib)}
  ProfileDeleted p ->
    lib
      { libProfiles = Map.delete p (libProfiles lib)
      , libMarks = Map.filterWithKey (\(p', _) _ -> p' /= p) (libMarks lib)
      }
  TargetSaved t -> lib {libTargets = Map.insert (targetId t) t (libTargets lib)}
  TargetDeleted t ->
    lib
      { libTargets = Map.delete t (libTargets lib)
      , libMarks = Map.filterWithKey (\(_, t') _ -> t' /= t) (libMarks lib)
      }
  MarkSet {eventProfile = p, eventTarget = t, eventItem = item, eventMark = mark} ->
    let update marks = case mark of
          Nothing -> Map.delete item marks
          Just m -> Map.insert item m marks
        updated = update (marksFor p t lib)
     in lib
          { libMarks =
              if Map.null updated
                then Map.delete (p, t) (libMarks lib)
                else Map.insert (p, t) updated (libMarks lib)
          }
  LintConfigured settings -> lib {libLint = settings}
  SourceLinked l -> lib {libLinks = Map.insert (linkEntry l) l (libLinks lib)}
  SourceUnlinked e -> lib {libLinks = Map.delete e (libLinks lib)}
  RollSaved r -> lib {libRolls = Map.insert (rollEntry r) r (libRolls lib)}
  RollRemoved e -> lib {libRolls = Map.delete e (libRolls lib)}
  WorkDaySaved d -> lib {libWorkDays = Map.insert (workDayId d) d (libWorkDays lib)}
  WorkDaysAttributed {eventDays = days, eventAttribution = a} ->
    lib {libWorkDays = List.foldl' (\m d -> Map.adjust (\w -> w {workAttribution = a}) d m) (libWorkDays lib) days}
  WorkDayDeleted d -> lib {libWorkDays = Map.delete d (libWorkDays lib)}
  TagsGrouped {eventTags = tags, eventGroup = g} ->
    lib {libTags = List.foldl' (\m t -> Map.adjust (\tag -> tag {tagGroup = g}) t m) (libTags lib) tags}
  PersonSaved p -> lib {libPeople = Map.insert (personId p) p (libPeople lib)}
  PersonDeleted p -> lib {libPeople = Map.delete p (libPeople lib)}
  TagsApplied {eventItems = items, eventAdd = add, eventRemove = remove} ->
    let retag tags = filter (`notElem` remove) tags <> filter (`notElem` tags) (List.nub add)
        one l = \case
          EntryRef i -> l {libEntries = Map.adjust (\e -> e {entryTags = retag (entryTags e)}) i (libEntries l)}
          BulletRef i -> l {libBullets = Map.adjust (\b -> b {bulletTags = retag (bulletTags b)}) i (libBullets l)}
          ParagraphRef i -> l {libParagraphs = Map.adjust (\p -> p {paragraphTags = retag (paragraphTags p)}) i (libParagraphs l)}
     in List.foldl' one lib items

  PlacesSet {eventEntries = entries, eventPlace = place} ->
    lib {libEntries = List.foldl' (\m e -> Map.adjust (\entry -> entry {entryPlace = Just place}) e m) (libEntries lib) entries}

dropMarks :: [ItemRef] -> Library -> Library
dropMarks gone lib =
  lib
    { libMarks =
        Map.filter (not . Map.null) $
          Map.map (\marks -> List.foldl' (flip Map.delete) marks gone) (libMarks lib)
    }

-- Merging tag from into tag into: every reference to from becomes a
-- reference to into, then from is removed. An item that carried both keeps
-- one. A Target that weighted both keeps the weight of into.
mergeTag :: Id Tag -> Id Tag -> Library -> Library
mergeTag from into lib =
  lib
    { libTags = Map.delete from (libTags lib)
    , libEntries = Map.map (\e -> e {entryTags = swapTags (entryTags e)}) (libEntries lib)
    , libBullets = Map.map (\b -> b {bulletTags = swapTags (bulletTags b)}) (libBullets lib)
    , libParagraphs = Map.map (\p -> p {paragraphTags = swapTags (paragraphTags p)}) (libParagraphs lib)
    , libTargets = Map.map (\t -> t {targetWeights = swapWeights (targetWeights t)}) (libTargets lib)
    , libProfiles = Map.map (\p -> p {profileSections = map swapSection (profileSections p)}) (libProfiles lib)
    , libRolls = Map.map (\r -> r {rollQuery = swapQuery (rollQuery r)}) (libRolls lib)
    , libPeople = Map.map (\p -> p {personTags = swapTags (personTags p)}) (libPeople lib)
    }
  where
    swapTags tags = List.nub (map (\t -> if t == from then into else t) tags)
    swapWeights weights
      | any ((== into) . weightTag) weights = filter ((/= from) . weightTag) weights
      | otherwise = map (\w -> if weightTag w == from then w {weightTag = into} else w) weights
    swapSection s = s {sectionQuery = swapQuery (sectionQuery s)}
    swapQuery = \case
      QTag t | t == from -> QTag into
      QAnd qs -> QAnd (map swapQuery qs)
      QOr qs -> QOr (map swapQuery qs)
      QNot q -> QNot (swapQuery q)
      q -> q
