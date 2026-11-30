{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

-- | A stand-in for cabal that records each invocation and then runs the real cabal with the same arguments.
module CabalShim (
    CabalShim (..),
    installCabalShim,
    CabalInvocation (..),
    recordedInvocations,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Kind (Type)
import Data.List (sort, unsnoc)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import System.Directory (createDirectory, getPermissions, listDirectory, setOwnerExecutable, setPermissions)
import System.FilePath ((</>))
import Test.Tasty.HUnit (assertFailure)

-- | An installed stand-in.
type CabalShim :: Type
data CabalShim = CabalShim
    { shimDirectory :: FilePath
    -- ^ The directory that holds the executable named @cabal@, to put first on a search path.
    , shimRecords :: FilePath
    -- ^ The directory where each invocation leaves one record.
    }
    deriving stock (Show)

-- | One invocation of the stand-in.
type CabalInvocation :: Type
data CabalInvocation = CabalInvocation
    { invocationDirectory :: FilePath
    -- ^ The physical working directory of the invocation.
    , invocationArguments :: [String]
    }
    deriving stock (Eq, Show)

{- | Installs a stand-in below a scratch directory that runs the given cabal executable, which must be an absolute path.
The stand-in is a POSIX shell script that writes its working directory and its arguments, each terminated by a NUL byte, to a fresh record file.
-}
installCabalShim :: FilePath -> FilePath -> IO CabalShim
installCabalShim realCabal scratch = do
    let shim = CabalShim (scratch </> "cabal-shim") (scratch </> "cabal-invocations")
        script = shimDirectory shim </> "cabal"
    createDirectory (shimDirectory shim)
    createDirectory (shimRecords shim)
    ByteString.writeFile script (encodeUtf8 (shimScript realCabal (shimRecords shim)))
    permissions <- getPermissions script
    setPermissions script (setOwnerExecutable True permissions)
    pure shim

shimScript :: FilePath -> FilePath -> Text
shimScript realCabal records =
    Text.unlines
        [ "#!/bin/sh"
        , "record=$(mktemp " <> quoted (records </> "invocation.XXXXXX") <> ") || exit 70"
        , "printf '%s\\0' \"$(pwd -P)\" \"$@\" > \"$record\" || exit 70"
        , "exec " <> quoted realCabal <> " \"$@\""
        ]

-- | Quotes a word for the POSIX shell.
quoted :: FilePath -> Text
quoted word = "'" <> Text.replace "'" "'\\''" (Text.pack word) <> "'"

-- | Every invocation that the stand-in recorded so far.
recordedInvocations :: CabalShim -> IO [CabalInvocation]
recordedInvocations shim = do
    records <- sort <$> listDirectory (shimRecords shim)
    traverse (readRecord . (shimRecords shim </>)) records
  where
    readRecord :: FilePath -> IO CabalInvocation
    readRecord path = do
        fields <- ByteString.split 0 <$> ByteString.readFile path
        case unsnoc fields of
            Just (directory : arguments, terminator)
                | ByteString.null terminator -> pure (CabalInvocation (decode directory) (map decode arguments))
            _ -> assertFailure ("the cabal stand-in left a malformed record in " <> path)

    decode :: ByteString -> String
    decode = Text.unpack . decodeUtf8Lenient
