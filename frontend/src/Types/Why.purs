module Types.Why
  ( ListRef(..)
  , StepKey(..)
  , stepKeys
  , stepKeyName
  , StepResult(..)
  , RuleLine
  , Step
  , Trace
  , ScorePart
  , ItemWhy
  , ListSummary
  , Named
  , Stage
  , ListWhy
  , WhyItem
  , WhyList
  ) where

import Prelude

import Data.Maybe (Maybe)
import Data.Tuple (Tuple(..))
import Types.Compose (Draft)
import Types.Core (EntryT, Id, ItemRef, SectionT)
import Types.Wire (contents, readEnum, tagOf, taggedWith, unknownTag)
import Yoga.JSON (class ReadForeign, class WriteForeign, writeImpl)

-- Mirrors the backend's Types.Why. The backend writes every sentence;
-- this side only lays them out.

data ListRef
  = SectionList (Id SectionT)
  | RollList (Id EntryT)

derive instance Eq ListRef
derive instance Ord ListRef

instance ReadForeign ListRef where
  readImpl f = tagOf f >>= case _ of
    "SectionList" -> SectionList <$> contents f
    "RollList" -> RollList <$> contents f
    other -> unknownTag "ListRef" other

instance WriteForeign ListRef where
  writeImpl = case _ of
    SectionList i -> taggedWith "SectionList" i
    RollList i -> taggedWith "RollList" i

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

derive instance Eq StepKey
derive instance Ord StepKey

-- In the order the checks are reported.
stepKeys :: Array StepKey
stepKeys =
  [ StepSwitch, StepParent, StepSelf, StepKind, StepListExcluded, StepExcluded, StepRule, StepDays, StepElsewhere, StepLimit, StepText, StepUnexplained ]

stepKeyName :: StepKey -> String
stepKeyName = case _ of
  StepSwitch -> "StepSwitch"
  StepParent -> "StepParent"
  StepSelf -> "StepSelf"
  StepKind -> "StepKind"
  StepListExcluded -> "StepListExcluded"
  StepExcluded -> "StepExcluded"
  StepRule -> "StepRule"
  StepDays -> "StepDays"
  StepElsewhere -> "StepElsewhere"
  StepLimit -> "StepLimit"
  StepText -> "StepText"
  StepUnexplained -> "StepUnexplained"

instance ReadForeign StepKey where
  readImpl = readEnum "StepKey" (stepKeys <#> \k -> Tuple (stepKeyName k) k)

instance WriteForeign StepKey where
  writeImpl = writeImpl <<< stepKeyName

data StepResult = StepPassed | StepFailed | StepSkipped

derive instance Eq StepResult

instance ReadForeign StepResult where
  readImpl = readEnum "StepResult"
    [ Tuple "StepPassed" StepPassed, Tuple "StepFailed" StepFailed, Tuple "StepSkipped" StepSkipped ]

type RuleLine = { ruleDepth :: Int, ruleText :: String, ruleHolds :: Boolean }

type Step =
  { stepKey :: StepKey
  , stepTitle :: String
  , stepResult :: StepResult
  , stepDetail :: String
  , stepRule :: Array RuleLine
  }

type Trace =
  { traceList :: ListRef
  , traceName :: String
  , traceShown :: Boolean
  , traceSummary :: String
  , traceSteps :: Array Step
  }

type ScorePart = { scoreLabel :: String, scorePoints :: Int }

type ItemWhy =
  { whyItem :: ItemRef
  , whyTitle :: String
  , whyShown :: Boolean
  , whyTags :: Array String
  , whyScore :: Array ScorePart
  , whyTraces :: Array Trace
  }

type ListSummary =
  { listRef :: ListRef
  , listName :: String
  , listPrinted :: Int
  , listNote :: Maybe String
  }

type Named = { namedItem :: ItemRef, namedTitle :: String }

type Stage =
  { stageKey :: StepKey
  , stageTitle :: String
  , stageReached :: Int
  , stagePassed :: Int
  , stageStopped :: Array Named
  , stageStoppedCount :: Int
  }

type ListWhy =
  { listWhyRef :: ListRef
  , listWhyName :: String
  , listWhySettings :: Array String
  , listWhyStages :: Array Stage
  , listWhyPrinted :: Array Named
  }

type WhyItem = { whyItemDraft :: Draft, whyItemAbout :: ItemRef }

type WhyList = { whyListDraft :: Draft, whyListAbout :: ListRef }
