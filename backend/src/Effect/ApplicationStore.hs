module Effect.ApplicationStore (
  ApplicationStore (..),
  createApplication,
  listApplications,
  getApplication,
  setAttachment,
  setNotes,
  recordTransition,
  runApplicationStoreIO,
) where

import Data.Text (Text)
import Data.Time (UTCTime)
import Effectful
import Effectful.Dispatch.Dynamic

import qualified DB.ApplicationRows as DB
import DB.Pool (DBPool, runSession, runTransaction)
import Types.Id (Id)
import Types.Publish

data ApplicationStore :: Effect where
  CreateApplication :: Application -> UTCTime -> ApplicationStore m ()
  ListApplications :: ApplicationStore m [Application]
  GetApplication :: Id Application -> ApplicationStore m (Maybe Application)
  SetAttachment :: Id Application -> Attachment -> ApplicationStore m ()
  SetNotes :: Id Application -> Maybe Text -> ApplicationStore m ()
  RecordTransition :: Id Application -> StatusChange -> ApplicationStore m ()

type instance DispatchOf ApplicationStore = Dynamic

createApplication :: (ApplicationStore :> es) => Application -> UTCTime -> Eff es ()
createApplication application now = send (CreateApplication application now)

listApplications :: (ApplicationStore :> es) => Eff es [Application]
listApplications = send ListApplications

getApplication :: (ApplicationStore :> es) => Id Application -> Eff es (Maybe Application)
getApplication = send . GetApplication

setAttachment :: (ApplicationStore :> es) => Id Application -> Attachment -> Eff es ()
setAttachment application attachment = send (SetAttachment application attachment)

setNotes :: (ApplicationStore :> es) => Id Application -> Maybe Text -> Eff es ()
setNotes application notes = send (SetNotes application notes)

recordTransition :: (ApplicationStore :> es) => Id Application -> StatusChange -> Eff es ()
recordTransition application change = send (RecordTransition application change)

runApplicationStoreIO :: (IOE :> es) => DBPool -> Eff (ApplicationStore : es) a -> Eff es a
runApplicationStoreIO pool = interpret $ \_ -> \case
  CreateApplication application now -> liftIO (runSession pool (DB.insertApplication application now))
  ListApplications -> liftIO (runSession pool DB.listApplications)
  GetApplication application -> liftIO (runSession pool (DB.getApplication application))
  SetAttachment application attachment -> liftIO (runSession pool (DB.setAttachment application attachment))
  SetNotes application notes -> liftIO (runSession pool (DB.setNotes application notes))
  RecordTransition application change -> liftIO (runTransaction pool (DB.recordTransition application change))
