module Infector.Core.Timestamp (startedAt) where

import Data.Time.Clock (UTCTime, getCurrentTime)

startedAt :: IO UTCTime
startedAt = getCurrentTime
