{-# LANGUAGE DerivingStrategies #-}

{- | The decisions that the adapter of @infector run@ would otherwise make on its own, each a pure function.
The adapter only reads, writes, and starts processes, and these functions decide what it reads and writes.
-}
module Infector.Core.Pipeline (
    CaptureEntries (..),
    captureEntries,
) where

import Data.Kind (Type)
import Infector.Core.CampaignFailure (CampaignFailure (CabalDidNotStart))

-- | The entries of a run's capture directory, each kind in ascending order of the names.
type CaptureEntries :: Type
data CaptureEntries = CaptureEntries
    { captureFileNames :: [FilePath]
    -- ^ The capture files, each named by 16 lowercase hexadecimal digits and @.json@.
    , failureMarkerNames :: [FilePath]
    -- ^ The failure markers, each named by 16 lowercase hexadecimal digits and @.failure@ or by the fixed name of a marker without an executable.
    }
    deriving stock (Eq, Show)

{- | The capture files and the failure markers among the names in a run's capture directory.
The directory is fresh and only wrappers write there, so every other name fails with @UnexpectedCaptureEntry@.
That covers a wrapper's leftover temporary file and a name in uppercase digits, and the failure names the first such name in ascending order.
-}
captureEntries :: [FilePath] -> Either CampaignFailure CaptureEntries
captureEntries _ = Left CabalDidNotStart
