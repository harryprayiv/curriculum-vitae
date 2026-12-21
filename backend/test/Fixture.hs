module Fixture (
  uid,
  general,
  software,
  film,
  tagHaskell,
  tagNix,
  tagLighting,
  tagSenior,
  templates,
  baseEvents,
  baseLibrary,
  entry,
  bullet,
  inGeneral,
  build,
  resumeProfile,
  section,
  target,
  right,
  just,
) where

import Data.Text (Text)
import qualified Data.UUID as UUID
import Data.Word (Word32)

import Domain.Decide (decideAll, seedEvents)
import Domain.Library
import Types.Compose
import Types.Core
import Types.Events
import Types.Id (Id (..))

uid :: Word32 -> Id a
uid n = Id (UUID.fromWords 0 0 0 n)

general, software, film :: Id Register
general = uid 1
software = uid 2
film = uid 3

tagHaskell, tagNix, tagLighting, tagSenior :: Id Tag
tagHaskell = uid 10
tagNix = uid 11
tagLighting = uid 12
tagSenior = uid 13

templates :: [Template]
templates = [Template "ats-plain" "ATS plain" True [Resume, CoverLetter] "ats-plain" "plain"]

baseEvents :: [DomainEvent]
baseEvents =
  seedEvents general
    <> [ RegisterSaved (Register software "software" False)
       , RegisterSaved (Register film "film" False)
       , TagCreated (Tag tagHaskell Lang "haskell" Nothing)
       , TagCreated (Tag tagNix Tool "nix" Nothing)
       , TagCreated (Tag tagLighting Skill "lighting" (Just "Lighting"))
       , TagCreated (Tag tagSenior Level "senior" Nothing)
       ]

baseLibrary :: Library
baseLibrary = applyAll baseEvents emptyLibrary

inGeneral :: Text -> [Variant]
inGeneral t = [Variant general t]

entry :: Word32 -> EntryKind -> [Id Tag] -> DateRange -> Entry
entry n kind tags dates =
  Entry
    { entryId = uid n
    , entryKind = kind
    , entryTitle = "Entry"
    , entryOrganisation = Nothing
    , entryLocation = Nothing
    , entryPlace = Nothing
    , entryUrl = Nothing
    , entryDates = dates
    , entryPriority = Nothing
    , entryTags = tags
    , entryDescription = [Variant general ""]
    , entryBullets = []
    }

bullet :: Word32 -> Word32 -> [Id Tag] -> Bullet
bullet n owner tags = Bullet (uid n) (uid owner) tags [Variant general "Built a thing"] Nothing False

-- Apply commands to the base library through decide. A refusal is a test
-- failure, so fixtures cannot drift into states the rules forbid.
build :: [DomainEvent] -> Library
build events = case decideAll templates baseLibrary events of
  Right lib -> lib
  Left refusals -> error ("fixture refused: " <> show refusals)

section :: Word32 -> [EntryKind] -> Query -> Int -> Int -> Section
section n kinds query maxEntries maxBullets =
  Section (uid n) "Section" (BindEntries kinds) query maxEntries maxBullets Nothing

resumeProfile :: [Section] -> Profile
resumeProfile sections = Profile (uid 100) "Profile" Resume "ats-plain" sections Nothing

target :: [(Id Tag, Int)] -> Id Register -> [Id Register] -> Target
target weights register chain =
  Target (uid 200) "Target" [Weight t w | (t, w) <- weights] register chain

-- For tests: the value, or a test failure naming what was there instead.
right :: (Show e) => Either e a -> a
right = either (\e -> error ("expected Right, got Left " <> show e)) id

just :: Maybe a -> a
just = maybe (error "expected Just, got Nothing") id
