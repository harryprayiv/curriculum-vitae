module Server.Env (
  AppEnv (..),
  AppEffects,
  runApp,
) where

import Effectful
import Network.HTTP.Client (Manager)

import Config (Config (..))
import DB.Pool (DBPool)
import Domain.Token (Secret)
import Effect.ApplicationStore
import Effect.Clock
import Effect.GenUUID
import Effect.Geocode
import Effect.ImportStore
import Effect.LibraryStore
import Effect.Office
import Effect.Pdf
import Effect.SnapshotStore
import Effect.SourceFetch
import Infrastructure.Broadcast (Broadcaster)
import Logging (Log)
import Types.Api (Changed)

data AppEnv = AppEnv
  { envConfig :: Config
  , envPool :: DBPool
  , envLibrary :: LibraryCell
  , envChanges :: Broadcaster Changed
  , envSecret :: Secret
  , envTypst :: TypstConfig
  , envHttp :: Manager
  , envSources :: SourceSecrets
  , envPlaces :: GeocodeCache
  , envPlaceSource :: PlaceSource
  , envLog :: Log
  }

type AppEffects =
  '[ LibraryStore
   , SnapshotStore
   , ApplicationStore
   , ImportStore
   , Pdf
   , Office
   , Geocode
   , SourceFetch
   , Clock
   , GenUUID
   , IOE
   ]

-- Run a service with the production interpreters.
runApp :: AppEnv -> Eff AppEffects a -> IO a
runApp env =
  runEff
    . runGenUUIDIO
    . runClockIO
    . runSourceFetchIO (envHttp env) (envSources env)
    . runGeocode (envHttp env) (envPlaceSource env) (envPlaces env)
    . runOfficePandoc (configPandoc (envConfig env))
    . runPdfTypst (envTypst env)
    . runImportStoreIO (envPool env)
    . runApplicationStoreIO (envPool env)
    . runSnapshotStoreIO (envPool env)
    . runLibraryStoreIO (envPool env) (envLibrary env) (typstTemplates (envTypst env)) (envChanges env)
