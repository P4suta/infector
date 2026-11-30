module Infector.Core.EpochStamp (stampedAt) where

import Data.Time.Clock.POSIX (POSIXTime, getPOSIXTime)

stampedAt :: IO POSIXTime
stampedAt = getPOSIXTime
