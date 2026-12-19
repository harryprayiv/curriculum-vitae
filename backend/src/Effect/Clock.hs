module Effect.Clock (
  Clock (..),
  currentTime,
  zoneAt,
  runClockIO,
  runClockPure,
) where

import Data.Time (TimeZone, UTCTime, getCurrentTime, getTimeZone, utc)
import Effectful
import Effectful.Dispatch.Dynamic

-- The time now, and the server's time zone as it was at a given instant,
-- with daylight saving time applied for that instant.
data Clock :: Effect where
  CurrentTime :: Clock m UTCTime
  ZoneAt :: UTCTime -> Clock m TimeZone

type instance DispatchOf Clock = Dynamic

currentTime :: (Clock :> es) => Eff es UTCTime
currentTime = send CurrentTime

zoneAt :: (Clock :> es) => UTCTime -> Eff es TimeZone
zoneAt = send . ZoneAt

runClockIO :: (IOE :> es) => Eff (Clock : es) a -> Eff es a
runClockIO = interpret $ \_ -> \case
  CurrentTime -> liftIO getCurrentTime
  ZoneAt t -> liftIO (getTimeZone t)

runClockPure :: UTCTime -> Eff (Clock : es) a -> Eff es a
runClockPure t = interpret $ \_ -> \case
  CurrentTime -> pure t
  ZoneAt _ -> pure utc
