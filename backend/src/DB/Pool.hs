module DB.Pool (
  DBPool,
  connect,
  runSession,
  runTransaction,
  ddl,
  req,
  opt,
  jsonParam,
  jsonColumn,
  col,
  colMaybe,
) where

import Control.Exception (throwIO)
import Control.Monad.Error.Class (catchError, throwError)
import Data.Aeson (FromJSON, ToJSON, toJSON)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Types as Aeson
import Data.ByteString (ByteString)
import Data.Functor.Contravariant ((>$<))
import Data.Text (Text)
import qualified Data.Text as T
import qualified Hasql.Connection.Setting as ConnSetting
import qualified Hasql.Connection.Setting.Connection as ConnSetting.Conn
import qualified Hasql.Decoders as Decoders
import qualified Hasql.Encoders as Encoders
import qualified Hasql.Pool as Pool
import qualified Hasql.Pool.Config as PoolConfig
import qualified Hasql.Session as Session
import qualified Hasql.Statement as Statement

type DBPool = Pool.Pool

-- Open the pool from a libpq connection string, for example
-- "host=/run/postgresql dbname=curriculum_vitae", and check it with one
-- query so a wrong setting fails at startup.
connect :: Text -> Int -> IO DBPool
connect connectionString size = do
  pool <-
    Pool.acquire $
      PoolConfig.settings
        [ PoolConfig.size size
        , PoolConfig.acquisitionTimeout 30
        , PoolConfig.staticConnectionSettings
            [ConnSetting.connection (ConnSetting.Conn.string connectionString)]
        ]
  result <- Pool.use pool (Session.statement () (ddl "SELECT 1"))
  case result of
    Left err -> throwIO (userError ("Database connection failed: " <> show err))
    Right () -> pure pool

runSession :: DBPool -> Session.Session a -> IO a
runSession pool session = do
  result <- Pool.use pool session
  case result of
    Left err -> throwIO (userError (show err))
    Right value -> pure value

-- Run a session inside one SQL transaction on one pooled connection. A
-- failing statement rolls back and the error is rethrown. The explicit
-- ROLLBACK matters because the pool hands the same connection to the next
-- caller.
runTransaction :: DBPool -> Session.Session a -> IO a
runTransaction pool body = runSession pool $ do
  Session.sql "BEGIN ISOLATION LEVEL READ COMMITTED"
  result <-
    body `catchError` \err -> do
      Session.sql "ROLLBACK" `catchError` \_ -> pure ()
      throwError err
  Session.sql "COMMIT"
  pure result

ddl :: ByteString -> Statement.Statement () ()
ddl sql = Statement.Statement sql Encoders.noParams Decoders.noResult False

-- A required parameter taken from the statement's argument.
req :: (a -> b) -> Encoders.Value b -> Encoders.Params a
req f value = f >$< Encoders.param (Encoders.nonNullable value)

-- A nullable parameter.
opt :: (a -> Maybe b) -> Encoders.Value b -> Encoders.Params a
opt f value = f >$< Encoders.param (Encoders.nullable value)

-- A value stored as JSONB through its ToJSON instance.
jsonParam :: (ToJSON b) => (a -> b) -> Encoders.Params a
jsonParam f = req (toJSON . f) Encoders.jsonb

col :: Decoders.Value a -> Decoders.Row a
col = Decoders.column . Decoders.nonNullable

colMaybe :: Decoders.Value a -> Decoders.Row (Maybe a)
colMaybe = Decoders.column . Decoders.nullable

-- A JSONB column read back through FromJSON. A value that does not decode
-- fails the query: stored JSON is written by this program only, so a
-- failure here is a bug or a hand edit, and it should be loud.
jsonColumn :: (FromJSON a) => Decoders.Row a
jsonColumn = col (Decoders.refine parse Decoders.jsonb)
  where
    parse :: (FromJSON a) => Aeson.Value -> Either Text a
    parse value = either (Left . T.pack) Right (Aeson.parseEither Aeson.parseJSON value)
