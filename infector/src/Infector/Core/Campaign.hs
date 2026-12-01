{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The decisions of @infector run@ between its command line and its report, each a pure function of what the adapters read.
Each decision gives its result or the 'CampaignFailure' that stops the campaign.
When more than one failure applies to one decision, the decision names one of them, and which one stays unspecified unless its own documentation fixes an order.
-}
module Infector.Core.Campaign (
    packageDescriptionFile,
    requireTestSuites,
    CabalEnding (..),
    buildOutcome,
) where

import Data.ByteString (ByteString)
import Data.Kind (Type)
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Infector.Core.CampaignFailure (CampaignFailure (CabalDidNotStart, SuiteWithoutCapture))

{- | The one package description of the project root, given the names of the root's regular files.
Exactly one name must end in @.cabal@.
No such name fails with @MissingPackageDescription@, and more than one fails with @AmbiguousPackageDescriptions@ and their names in ascending order.
-}
packageDescriptionFile :: [FilePath] -> Either CampaignFailure FilePath
packageDescriptionFile _ = Left CabalDidNotStart

{- | The names of the test suites of the package description at this path with these bytes, in the order of the description.
A package without a test suite fails with @PackageWithoutTestSuite@ before cabal starts.
A description that Cabal-syntax can't read fails with @UnreadablePackage@.
-}
requireTestSuites :: FilePath -> ByteString -> Either CampaignFailure (NonEmpty Text)
requireTestSuites _ _ = Left CabalDidNotStart

-- | How the process of cabal ended.
type CabalEnding :: Type
data CabalEnding
    = -- | Cabal exited with this status.
      CabalExited Int
    | -- | The process of cabal didn't start.
      CabalNotStarted
    deriving stock (Eq, Show)

{- | Whether the campaign goes on after the build, given how cabal ended and the lines of the failure markers in the capture directory.
A marker fails with @CaptureFailed@ and the markers' lines in ascending order, whatever cabal's ending was.
Otherwise cabal that didn't start fails with @CabalDidNotStart@, and a status other than 0 fails with @BuildFailedWithStatus@.
Otherwise the campaign goes on.
-}
buildOutcome :: CabalEnding -> [Text] -> Either CampaignFailure ()
buildOutcome _ _ = Left (SuiteWithoutCapture "stub")
