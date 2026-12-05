-- | The contract files that the tests of the plugin and of the command-line tool share, below @plugin/fixtures/contract@ of this package.
module ContractFiles (readContractFile) where

import Control.Exception (IOException, try)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Test.Tasty.HUnit (assertFailure)

-- | Reads a shared contract file relative to the package directory, where cabal runs the suite.
readContractFile :: FilePath -> IO ByteString
readContractFile name = do
    let path = "plugin/fixtures/contract/" <> name
    result <- try @IOException (ByteString.readFile path)
    either (\problem -> assertFailure ("cannot read the shared contract file " <> path <> "; run this suite through cabal from the infector package: " <> show problem)) pure result
