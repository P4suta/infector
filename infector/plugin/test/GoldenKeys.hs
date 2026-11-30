{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Mutant keys with their netstring encodings written by hand and their ids computed by the system @md5@ tool.
Each id is the first 16 hexadecimal digits that @printf '%s' '<netstrings>' | md5@ printed.
-}
module GoldenKeys (
    GoldenKey (..),
    goldenKeys,
    plusToMinus,
    emptiedStringLiteral,
    negatedCondition,
    nonAsciiPath,
    buildKey,
) where

import Data.Kind (Type)
import Data.Text (Text)
import Infector.Protocol.MutantIdentity (MutantKey (MutantKey), parseOperatorId, parseSourcePath, sourceSpan)
import Test.Tasty.HUnit (assertFailure)

type GoldenKey :: Type
data GoldenKey = GoldenKey
    { goldenDescription :: String
    , goldenPath :: Text
    , goldenSpan :: (Int, Int, Int, Int)
    -- ^ The start line, start column, end line, and end column.
    , goldenOperator :: Text
    , goldenVariant :: Text
    , goldenOriginal :: Text
    , goldenReplacement :: Text
    , goldenNetstrings :: Text
    -- ^ The netstring encoding of the nine fields, whose UTF-8 bytes md5 hashed.
    , goldenId :: Text
    }
    deriving stock (Show)

goldenKeys :: [GoldenKey]
goldenKeys = [plusToMinus, emptiedStringLiteral, negatedCondition, nonAsciiPath]

plusToMinus :: GoldenKey
plusToMinus =
    GoldenKey
        { goldenDescription = "a plus in ASCII source"
        , goldenPath = "src/Layout.hs"
        , goldenSpan = (6, 28, 6, 29)
        , goldenOperator = "arithmetic-operator"
        , goldenVariant = "plus-to-minus"
        , goldenOriginal = "+"
        , goldenReplacement = "-"
        , goldenNetstrings = "13:src/Layout.hs,1:6,2:28,1:6,2:29,19:arithmetic-operator,13:plus-to-minus,1:+,1:-,"
        , goldenId = "b7a283aa95a37618"
        }

emptiedStringLiteral :: GoldenKey
emptiedStringLiteral =
    GoldenKey
        { goldenDescription = "a string literal with non-ASCII letters, quotation marks, and backslashes"
        , goldenPath = "src/Layout.hs"
        , goldenSpan = (9, 12, 9, 31)
        , goldenOperator = "string-literal"
        , goldenVariant = "empty-string"
        , goldenOriginal = "\"Größe: \\\"x\\\" \\\\ y\""
        , goldenReplacement = "\"\""
        , goldenNetstrings = "13:src/Layout.hs,1:9,2:12,1:9,2:31,14:string-literal,12:empty-string,21:\"Größe: \\\"x\\\" \\\\ y\",2:\"\","
        , goldenId = "4645e397e84d55e6"
        }

negatedCondition :: GoldenKey
negatedCondition =
    GoldenKey
        { goldenDescription = "a negated condition with an empty variant"
        , goldenPath = "app/main.hs"
        , goldenSpan = (12, 7, 12, 12)
        , goldenOperator = "condition-negation"
        , goldenVariant = ""
        , goldenOriginal = "n > 0"
        , goldenReplacement = "not (n > 0)"
        , goldenNetstrings = "11:app/main.hs,2:12,1:7,2:12,2:12,18:condition-negation,0:,5:n > 0,11:not (n > 0),"
        , goldenId = "89599681595867c9"
        }

nonAsciiPath :: GoldenKey
nonAsciiPath =
    GoldenKey
        { goldenDescription = "a non-ASCII path"
        , goldenPath = "src/Layout/Ébauche.hs"
        , goldenSpan = (3, 15, 3, 22)
        , goldenOperator = "string-literal"
        , goldenVariant = "empty-string"
        , goldenOriginal = "\"naïve\""
        , goldenReplacement = "\"\""
        , goldenNetstrings = "22:src/Layout/Ébauche.hs,1:3,2:15,1:3,2:22,14:string-literal,12:empty-string,8:\"naïve\",2:\"\","
        , goldenId = "6af09ddcc2239260"
        }

-- | Builds the key through the validating constructors, and fails the test when any of them rejects a field.
buildKey :: GoldenKey -> IO MutantKey
buildKey golden =
    MutantKey
        <$> valid (parseSourcePath (goldenPath golden))
        <*> valid (sourceSpan startLine startColumn endLine endColumn)
        <*> valid (parseOperatorId (goldenOperator golden))
        <*> pure (goldenVariant golden)
        <*> pure (goldenOriginal golden)
        <*> pure (goldenReplacement golden)
  where
    (startLine, startColumn, endLine, endColumn) = goldenSpan golden

    valid :: (Show rejection) => Either rejection a -> IO a
    valid = either (\rejection -> assertFailure ("the golden key " <> goldenDescription golden <> " has a rejected field: " <> show rejection)) pure
