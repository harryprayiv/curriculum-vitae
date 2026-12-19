module Service.TrackApplications (
  create,
  attach,
  updateNotes,
  transition,
) where

import qualified Data.Text as T
import Effectful

import DB.SnapshotRows (SnapshotRow (..))
import Effect.ApplicationStore
import Effect.Clock
import Effect.GenUUID
import Effect.SnapshotStore
import Service.Error
import State.ApplicationMachine (runApplicationCommand)
import Types.Compose (ResolvedDocument (..))
import Types.Core (DocumentKind (..))
import Types.Id (Id)
import Types.Publish

create ::
  (ApplicationStore :> es, Clock :> es, GenUUID :> es) =>
  NewApplication ->
  Eff es (Either ServiceError Application)
create new
  | T.null (T.strip (newCompany new)) = pure (Left (Refused ["An application needs a company."]))
  | T.null (T.strip (newRole new)) = pure (Left (Refused ["An application needs a role title."]))
  | otherwise = do
      application <- nextId
      now <- currentTime
      let created =
            Application
              { applicationId = application
              , applicationCompany = newCompany new
              , applicationRole = newRole new
              , applicationDate = newDate new
              , applicationNotes = newNotes new
              , applicationStatus = Drafted
              , applicationResume = Nothing
              , applicationLetter = Nothing
              , applicationHistory = []
              }
      createApplication created now
      pure (Right created)

found :: (ApplicationStore :> es) => Id Application -> Eff es (Either ServiceError Application)
found application = orNotFound "The application does not exist." <$> getApplication application

reread :: (ApplicationStore :> es) => Id Application -> Eff es (Either ServiceError Application)
reread = found

-- Set which snapshots the application sends. Allowed only while Drafted:
-- once sent, the attachments are the record of what was sent. The resume
-- slot takes a resume snapshot and the letter slot a cover letter snapshot.
attach ::
  (ApplicationStore :> es, SnapshotStore :> es) =>
  Id Application ->
  Attachment ->
  Eff es (Either ServiceError Application)
attach application attachment = do
  current <- found application
  case current of
    Left err -> pure (Left err)
    Right existing
      | applicationStatus existing /= Drafted ->
          pure (Left (Refused ["Snapshots can only be attached while the application is drafted."]))
      | otherwise -> do
          resume <- check Resume "resume" (attachResume attachment)
          letter <- check CoverLetter "cover letter" (attachLetter attachment)
          case resume <> letter of
            [] -> setAttachment application attachment >> reread application
            problems -> pure (Left (Refused problems))
  where
    check _ _ Nothing = pure []
    check kind name (Just snapshot) = do
      row <- getSnapshotRow snapshot
      pure $ case row of
        Nothing -> ["The " <> name <> " snapshot does not exist."]
        Just r
          | rdKind (snapshotRowDocument r) /= kind -> ["That snapshot is not a " <> name <> "."]
          | otherwise -> []

updateNotes ::
  (ApplicationStore :> es) =>
  Id Application ->
  NotesUpdate ->
  Eff es (Either ServiceError Application)
updateNotes application update = do
  current <- found application
  case current of
    Left err -> pure (Left err)
    Right existing
      | applicationStatus existing /= Drafted ->
          pure (Left (Refused ["Notes can only be changed while the application is drafted."]))
      | otherwise -> setNotes application (notesText update) >> reread application

-- Move the application through its state machine and record the change
-- with the time it happened.
transition ::
  (ApplicationStore :> es, Clock :> es) =>
  Id Application ->
  ApplicationCommand ->
  Eff es (Either ServiceError Application)
transition application command = do
  current <- found application
  case current of
    Left err -> pure (Left err)
    Right existing ->
      case runApplicationCommand (applicationResume existing /= Nothing) (applicationStatus existing) command of
        Left reason -> pure (Left (Refused [reason]))
        Right to -> do
          now <- currentTime
          recordTransition application (StatusChange (applicationStatus existing) to now)
          reread application
