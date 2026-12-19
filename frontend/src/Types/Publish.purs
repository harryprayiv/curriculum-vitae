module Types.Publish where

import Prelude

import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Types.Compose (RenderOverride, ResolvedDocument)
import Types.Core (ApplicationT, DocumentKind, Id, SnapshotT, TokenT)
import Types.Wire (readEnum)
import Yoga.JSON (class ReadForeign, class WriteForeign, writeImpl)

type ShareToken =
  { tokenId :: Id TokenT
  , tokenSnapshot :: Id SnapshotT
  , tokenValue :: String
  , tokenIssuedAt :: String
  , tokenRevokedAt :: Maybe String
  }

type Snapshot =
  { snapshotId :: Id SnapshotT
  , snapshotDocument :: ResolvedDocument
  , snapshotProfileName :: String
  , snapshotTargetName :: String
  , snapshotOverride :: RenderOverride
  , snapshotPosition :: Int
  , snapshotPublishedAt :: String
  , snapshotTokens :: Array ShareToken
  }

type SnapshotSummary =
  { summaryId :: Id SnapshotT
  , summaryKind :: DocumentKind
  , summaryProfileName :: String
  , summaryTargetName :: String
  , summaryPublishedAt :: String
  , summaryTokens :: Array ShareToken
  }

-- Application status. The backend's State.ApplicationMachine decides every
-- transition; legalCommands below only decides which buttons to show.
data ApplicationStatus = Drafted | Sent | Interviewing | Offer | Rejected | Withdrawn

derive instance Eq ApplicationStatus

statusName :: ApplicationStatus -> String
statusName = case _ of
  Drafted -> "Drafted"
  Sent -> "Sent"
  Interviewing -> "Interviewing"
  Offer -> "Offer"
  Rejected -> "Rejected"
  Withdrawn -> "Withdrawn"

instance ReadForeign ApplicationStatus where
  readImpl = readEnum "ApplicationStatus"
    ([ Drafted, Sent, Interviewing, Offer, Rejected, Withdrawn ] <#> \s -> Tuple (statusName s) s)

instance WriteForeign ApplicationStatus where
  writeImpl = writeImpl <<< statusName

type StatusChange = { changeFrom :: ApplicationStatus, changeTo :: ApplicationStatus, changeAt :: String }

type Application =
  { applicationId :: Id ApplicationT
  , applicationCompany :: String
  , applicationRole :: String
  , applicationDate :: String
  , applicationNotes :: Maybe String
  , applicationStatus :: ApplicationStatus
  , applicationResume :: Maybe (Id SnapshotT)
  , applicationLetter :: Maybe (Id SnapshotT)
  , applicationHistory :: Array StatusChange
  }

type NewApplication =
  { newCompany :: String
  , newRole :: String
  , newDate :: String
  , newNotes :: Maybe String
  }

type Attachment = { attachResume :: Maybe (Id SnapshotT), attachLetter :: Maybe (Id SnapshotT) }

type NotesUpdate = { notesText :: Maybe String }

data ApplicationCommand = MarkSent | StartInterviewing | ReceiveOffer | MarkRejected | Withdraw

commandName :: ApplicationCommand -> String
commandName = case _ of
  MarkSent -> "MarkSent"
  StartInterviewing -> "StartInterviewing"
  ReceiveOffer -> "ReceiveOffer"
  MarkRejected -> "MarkRejected"
  Withdraw -> "Withdraw"

commandLabel :: ApplicationCommand -> String
commandLabel = case _ of
  MarkSent -> "Mark sent"
  StartInterviewing -> "Interviewing"
  ReceiveOffer -> "Offer received"
  MarkRejected -> "Rejected"
  Withdraw -> "Withdraw"

instance WriteForeign ApplicationCommand where
  writeImpl = writeImpl <<< commandName

-- Which commands to offer for a status. A draft can be withdrawn without
-- ever being sent. Offer, Rejected and Withdrawn are terminal.
legalCommands :: ApplicationStatus -> Array ApplicationCommand
legalCommands = case _ of
  Drafted -> [ MarkSent, Withdraw ]
  Sent -> [ StartInterviewing, MarkRejected, Withdraw ]
  Interviewing -> [ ReceiveOffer, MarkRejected, Withdraw ]
  _ -> []

isRevoked :: ShareToken -> Boolean
isRevoked t = t.tokenRevokedAt /= Nothing
