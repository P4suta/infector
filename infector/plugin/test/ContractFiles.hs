-- | The contract files that the tests of the plugin and of the command-line tool share, below @fixtures/contract@ of the plugin package.
module ContractFiles (readContractFile) where

import Control.Exception (IOException, try)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Test.Tasty.HUnit (assertFailure)

-- | Reads a contract file relative to the package directory, where cabal runs the suite.
readContractFile :: FilePath -> IO ByteString
readContractFile name = do
    let path = "fixtures/contract/" <> name
    result <- try @IOException (ByteString.readFile path)
    either (\problem -> assertFailure ("cannot read the contract file " <> path <> "; run this suite through cabal from the plugin package: " <> show problem)) pure result
