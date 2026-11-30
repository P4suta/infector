module Infector.Core.RunClock (startedAt) where

import Data.Time (UTCTime, getCurrentTime)

startedAt :: IO UTCTime
startedAt = getCurrentTime
