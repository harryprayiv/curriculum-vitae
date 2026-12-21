module Types.Why (
  ListRef (..),
  StepKey (..),
  StepResult (..),
  RuleLine (..),
  Step (..),
  Trace (..),
  ScorePart (..),
  ItemWhy (..),
  ListSummary (..),
  Named (..),
  Stage (..),
  ListWhy (..),
  WhyItem (..),
  WhyList (..),
) where

import Data.Aeson (FromJSON, ToJSON)
import Data.OpenApi (ToSchema)
import Data.Text (Text)
import GHC.Generics (Generic)

import Types.Compose (Draft, Section)
import Types.Core (Entry, ItemRef)
import Types.Id (Id)

-- A place in a document where items are chosen: a section of the profile,
-- or the list of entries printed under one entry (its roll).
data ListRef
  = SectionList (Id Section)
  | RollList (Id Entry)
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- The checks an item goes through on its way into a list (D75). The order
-- of the constructors is the order the checks are reported in.
data StepKey
  = StepSwitch
  | StepParent
  | StepSelf
  | StepKind
  | StepListExcluded
  | StepExcluded
  | StepRule
  | StepDays
  | StepElsewhere
  | StepLimit
  | StepText
  | StepUnexplained
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- StepSkipped: an earlier check failed, or the check does not apply.
data StepResult
  = StepPassed
  | StepFailed
  | StepSkipped
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- One line of a tag rule written out, and whether the item meets it.
data RuleLine = RuleLine
  { ruleDepth :: Int
  , ruleText :: Text
  , ruleHolds :: Bool
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data Step = Step
  { stepKey :: StepKey
  , stepTitle :: Text
  , stepResult :: StepResult
  , stepDetail :: Text
  , stepRule :: [RuleLine]
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- What happened to one item in one list.
data Trace = Trace
  { traceList :: ListRef
  , traceName :: Text
  , traceShown :: Bool
  , traceSummary :: Text
  , traceSteps :: [Step]
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ScorePart = ScorePart
  { scoreLabel :: Text
  , scorePoints :: Int
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- Everything about one item in one document: its tags, what the target
-- gives it for them, and one trace per list that could hold it.
data ItemWhy = ItemWhy
  { whyItem :: ItemRef
  , whyTitle :: Text
  , whyShown :: Bool
  , whyTags :: [Text]
  , whyScore :: [ScorePart]
  , whyTraces :: [Trace]
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ListSummary = ListSummary
  { listRef :: ListRef
  , listName :: Text
  , listPrinted :: Int
  , listNote :: Maybe Text
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data Named = Named
  { namedItem :: ItemRef
  , namedTitle :: Text
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- One check of a list seen from the list's side: how many items reached
-- it, how many passed, and the ones it stopped. stageStopped holds at most
-- 300 of them, most recent first; stageStoppedCount is the true number.
data Stage = Stage
  { stageKey :: StepKey
  , stageTitle :: Text
  , stageReached :: Int
  , stagePassed :: Int
  , stageStopped :: [Named]
  , stageStoppedCount :: Int
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ListWhy = ListWhy
  { listWhyRef :: ListRef
  , listWhyName :: Text
  , listWhySettings :: [Text]
  , listWhyStages :: [Stage]
  , listWhyPrinted :: [Named]
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data WhyItem = WhyItem
  { whyItemDraft :: Draft
  , whyItemAbout :: ItemRef
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data WhyList = WhyList
  { whyListDraft :: Draft
  , whyListAbout :: ListRef
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)
