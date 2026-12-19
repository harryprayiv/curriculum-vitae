module Effect.Clock (
  Clock (..),
  currentTime,
  runClockIO,
  runClockPure,
) where

import Data.Time (UTCTime, getCurrentTime)
import Effectful
import Effectful.Dispatch.Dynamic

data Clock :: Effect where
  CurrentTime :: Clock m UTCTime

type instance DispatchOf Clock = Dynamic

currentTime :: (Clock :> es) => Eff es UTCTime
currentTime = send CurrentTime

runClockIO :: (IOE :> es) => Eff (Clock : es) a -> Eff es a
runClockIO = interpret $ \_ -> \case
  CurrentTime -> liftIO getCurrentTime

runClockPure :: UTCTime -> Eff (Clock : es) a -> Eff es a
runClockPure t = interpret $ \_ -> \case
  CurrentTime -> pure t
