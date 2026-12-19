{-# LANGUAGE EmptyCase #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-star-is-type -Wno-unused-top-binds #-}

module State.ApplicationMachine (
  AppVertex (..),
  AppTopology,
  AppState (..),
  SomeAppState (..),
  fromStatus,
  statusOf,
  AppOutcome (..),
  runApplicationCommand,
  legalTargets,
) where

import Crem.BaseMachine (ActionResult (..), pureResult)
import Crem.Render.RenderableVertices (RenderableVertices (..))
import Crem.Topology (Topology (..))
import Data.Functor.Identity (Identity, runIdentity)
import Data.Singletons.Base.TH
import Data.Text (Text)

import Types.Publish (ApplicationCommand (..), ApplicationStatus (..))

$( singletons
    [d|
      data AppVertex
        = VDrafted
        | VSent
        | VInterviewing
        | VOffer
        | VRejected
        | VWithdrawn
        deriving (Eq, Show)
      |]
 )

deriving instance Enum AppVertex
deriving instance Bounded AppVertex

instance RenderableVertices AppVertex where
  vertices = [minBound .. maxBound]

-- The legal transitions, checked by the compiler: an action that tried to
-- move Offer to Sent would not type check. Every vertex may stay where it
-- is, which is what a refused command does. Drafted may go straight to
-- Withdrawn, so a practice draft can be closed without ever being sent.
type AppTopology =
  'Topology
    '[ '( 'VDrafted, '[ 'VDrafted, 'VSent, 'VWithdrawn])
     , '( 'VSent, '[ 'VSent, 'VInterviewing, 'VRejected, 'VWithdrawn])
     , '( 'VInterviewing, '[ 'VInterviewing, 'VOffer, 'VRejected, 'VWithdrawn])
     , '( 'VOffer, '[ 'VOffer])
     , '( 'VRejected, '[ 'VRejected])
     , '( 'VWithdrawn, '[ 'VWithdrawn])
     ]

-- Drafted carries whether a resume Snapshot is attached, because that is
-- the guard on Drafted to Sent.
data AppState (v :: AppVertex) where
  DraftedState :: Bool -> AppState 'VDrafted
  SentState :: AppState 'VSent
  InterviewingState :: AppState 'VInterviewing
  OfferState :: AppState 'VOffer
  RejectedState :: AppState 'VRejected
  WithdrawnState :: AppState 'VWithdrawn

data SomeAppState = forall v. SomeAppState (AppState v)

fromStatus :: Bool -> ApplicationStatus -> SomeAppState
fromStatus hasResume = \case
  Drafted -> SomeAppState (DraftedState hasResume)
  Sent -> SomeAppState SentState
  Interviewing -> SomeAppState InterviewingState
  Offer -> SomeAppState OfferState
  Rejected -> SomeAppState RejectedState
  Withdrawn -> SomeAppState WithdrawnState

statusOf :: AppState v -> ApplicationStatus
statusOf = \case
  DraftedState _ -> Drafted
  SentState -> Sent
  InterviewingState -> Interviewing
  OfferState -> Offer
  RejectedState -> Rejected
  WithdrawnState -> Withdrawn

data AppOutcome
  = Moved ApplicationStatus ApplicationStatus
  | Refused Text
  deriving (Eq, Show)

type Result v = ActionResult Identity AppTopology AppState v AppOutcome

action :: AppState v -> ApplicationCommand -> Result v
action st@(DraftedState hasResume) = \case
  MarkSent
    | hasResume -> pureResult (Moved Drafted Sent) SentState
    | otherwise -> stay st "An application cannot be sent without an attached resume snapshot."
  Withdraw -> pureResult (Moved Drafted Withdrawn) WithdrawnState
  _ -> stay st "A drafted application can only be sent or withdrawn."
action st@SentState = \case
  StartInterviewing -> pureResult (Moved Sent Interviewing) InterviewingState
  MarkRejected -> pureResult (Moved Sent Rejected) RejectedState
  Withdraw -> pureResult (Moved Sent Withdrawn) WithdrawnState
  MarkSent -> stay st "The application was already sent."
  ReceiveOffer -> stay st "An offer follows interviewing."
action st@InterviewingState = \case
  ReceiveOffer -> pureResult (Moved Interviewing Offer) OfferState
  MarkRejected -> pureResult (Moved Interviewing Rejected) RejectedState
  Withdraw -> pureResult (Moved Interviewing Withdrawn) WithdrawnState
  _ -> stay st "The application is already in interviewing."
action st@OfferState = \_ -> stay st "An application with an offer is finished."
action st@RejectedState = \_ -> stay st "A rejected application is finished."
action st@WithdrawnState = \_ -> stay st "A withdrawn application is finished."

stay :: AppState v -> Text -> Result v
stay st reason = case st of
  DraftedState _ -> pureResult (Refused reason) st
  SentState -> pureResult (Refused reason) st
  InterviewingState -> pureResult (Refused reason) st
  OfferState -> pureResult (Refused reason) st
  RejectedState -> pureResult (Refused reason) st
  WithdrawnState -> pureResult (Refused reason) st

-- Run one command. hasResume says whether a resume Snapshot is attached.
runApplicationCommand :: Bool -> ApplicationStatus -> ApplicationCommand -> Either Text ApplicationStatus
runApplicationCommand hasResume status command =
  case fromStatus hasResume status of
    SomeAppState st -> case action st command of
      ActionResult m -> case fst (runIdentity m) of
        Moved _ to -> Right to
        Refused reason -> Left reason

-- The statuses reachable from a status in one step, for the frontend to
-- offer only legal moves.
legalTargets :: Bool -> ApplicationStatus -> [(ApplicationCommand, ApplicationStatus)]
legalTargets hasResume status =
  [ (command, to)
  | command <- [minBound .. maxBound]
  , Right to <- [runApplicationCommand hasResume status command]
  ]
