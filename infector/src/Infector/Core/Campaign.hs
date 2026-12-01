{-# LANGUAGE DerivingStrategies #-}

{- | The decisions of @infector run@ between its command line and its report, each a pure function of what the adapters read.
Each decision gives its result or the 'CampaignFailure' that stops the campaign.
When more than one failure applies to one decision, the decision names one of them, and which one stays unspecified unless its own documentation fixes an order.
-}
module Infector.Core.Campaign (
    packageDescriptionFile,
    requireTestSuites,
) where

import Data.ByteString (ByteString)
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Infector.Core.CampaignFailure (CampaignFailure (CabalDidNotStart))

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
