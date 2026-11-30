-- | The fixtures of the command-line tool's own tests, below @fixtures@ of this package.
module ToolFixtures (readToolFixture) where

import Control.Exception (IOException, try)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Test.Tasty.HUnit (assertFailure)

-- | Reads a fixture relative to @fixtures@ of the package directory, where cabal runs the suite.
readToolFixture :: FilePath -> IO ByteString
readToolFixture name = do
    let path = "fixtures/" <> name
    result <- try @IOException (ByteString.readFile path)
    either (\problem -> assertFailure ("cannot read the fixture " <> path <> "; run this suite through cabal from the infector package: " <> show problem)) pure result
