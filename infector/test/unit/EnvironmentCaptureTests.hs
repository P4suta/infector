{-# LANGUAGE OverloadedStrings #-}

{- | The wrapper's observation of what cabal changed, and the parent's resolution of a capture into a suite's environment.
Every environment here is synthetic, and no test reads the environment of the process.
-}
module EnvironmentCaptureTests (environmentCaptureTests) where

import Data.ByteString qualified as ByteString
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Infector.Core.CaptureProtocol (Salt, inheritedOf, nameFingerprint, saltFromBytes, snapshotOf)
import Infector.Core.EnvironmentChange (
    Observation (Observation),
    ObservationFailure (NameNotUnicode, ValueNotUnicode),
    ObservedChange (ObservedComposed, ObservedSet),
    SearchPathItem (AddedSegment, InheritedSegment, InheritedValue),
    observeEnvironment,
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

environmentCaptureTests :: TestTree
environmentCaptureTests =
    testGroup
        "environment capture"
        [ observationTests
        , testGroup
            "removal"
            [ observesResult "removes an inherited name that the wrapper's environment lacks, as its name fingerprint" [("OLD", "1"), ("PATH", "/bin")] [("PATH", "/bin")] (Right ([], ["OLD"]))
            , observesResult "removes an inherited name with the empty value" [("EMPTY", ""), ("PATH", "/bin")] [("PATH", "/bin")] (Right ([], ["EMPTY"]))
            , observesResult "removes one name and sets another in the same observation" [("OLD", "1")] [("NEW", "2")] (Right ([("NEW", ObservedSet "2")], ["OLD"]))
            ]
        , testGroup
            "valid Unicode"
            [ observesResult "refuses a set value with a lone surrogate, naming the variable alone" [] [("NEW", "a\xD800")] (Left (ValueNotUnicode "NEW"))
            , observesResult "refuses a name with a lone surrogate without naming it" [] [("NEW\xDC00", "1")] (Left NameNotUnicode)
            , observesResult "refuses an added segment with a lone surrogate, naming the variable alone" [("PATH", "/bin")] [("PATH", "/x\xD800:/bin")] (Left (ValueNotUnicode "PATH"))
            , observesResult "accepts a lone surrogate in the value of an unchanged variable, which stays off the disk" [("ODD", "a\xD800")] [("ODD", "a\xD800"), ("NEW", "1")] (Right ([("NEW", ObservedSet "1")], []))
            , observesResult
                "accepts a lone surrogate in an inherited segment, which the capture names by its place"
                [("PATH", "a\xD800:/bin")]
                [("PATH", "/x:a\xD800:/bin")]
                (Right ([("PATH", ObservedComposed (AddedSegment "/x" :| [InheritedValue]))], []))
            , observesResult "accepts a removed name with a lone surrogate, which the capture writes as its fingerprint" [("OLD\xD800", "1")] [] (Right ([], ["OLD\xD800"]))
            ]
        , testGroup
            "limits"
            [ observesResult
                "writes a segment copied from another variable as added text"
                [("FIRST", "/copied"), ("SECOND", "/own")]
                [("FIRST", "/copied"), ("SECOND", "/copied:/own")]
                (Right ([("SECOND", ObservedComposed (AddedSegment "/copied" :| [InheritedValue]))], []))
            , observesResult
                "writes inherited text inside a longer new segment as added text"
                [("PATH", "/inherited:/kept")]
                [("PATH", "/inherited/longer:/kept")]
                (Right ([("PATH", ObservedComposed (AddedSegment "/inherited/longer" :| [InheritedSegment 1]))], []))
            ]
        ]

{- | The observation of a snapshot's variables after cabal changed them.
Repeated segments get examples of their own, since the whole inherited sequence collapses only at its first occurrence.
-}
observationTests :: TestTree
observationTests =
    testGroup
        "observation"
        [ observes "leaves an unchanged variable out, beside a changed one" ':' [("HOME", "/home/user"), ("PATH", "/bin")] [("HOME", "/home/user"), ("PATH", "/x:/bin")] [("PATH", composed [AddedSegment "/x", InheritedValue])]
        , observes "sets a variable that isn't inherited to its value" ':' [("PATH", "/bin")] [("PATH", "/bin"), ("NEW", "/work/new")] [("NEW", ObservedSet "/work/new")]
        , observes
            "leaves every name that starts with INFECTOR_ out, inherited or not"
            ':'
            [("PATH", "/bin")]
            [("PATH", "/bin"), ("INFECTOR_CAPTURE_DIR", "/work/captures"), ("INFECTOR_ACTIVE", "x"), ("NEW", "1")]
            [("NEW", ObservedSet "1")]
        , observes "keeps the first entry of a repeated name" ':' [] [("NEW", "first"), ("NEW", "second")] [("NEW", ObservedSet "first")]
        , observes "sets a replaced value that keeps no inherited segment" ':' [("PATH", "/a:/b")] [("PATH", "/c")] [("PATH", ObservedSet "/c")]
        , observes "sets an inherited value that became empty, since the empty segment isn't inherited" ':' [("PATH", "/a")] [("PATH", "")] [("PATH", ObservedSet "")]
        , observes "collapses the inherited a:b:a seen as x:a:b:a into the added x and the inherited value" ':' [("PATH", "a:b:a")] [("PATH", "x:a:b:a")] [("PATH", composed [AddedSegment "x", InheritedValue])]
        , observes "collapses the inherited empty value seen as a: into the added a and the inherited value" ':' [("EMPTY", "")] [("EMPTY", "a:")] [("EMPTY", composed [AddedSegment "a", InheritedValue])]
        , observes "collapses the inherited empty value seen as : into the inherited value and its segment 0" ':' [("EMPTY", "")] [("EMPTY", ":")] [("EMPTY", composed [InheritedValue, InheritedSegment 0])]
        , observes "matches a repeated inherited segment by its first index" ':' [("PATH", "a:a")] [("PATH", "a")] [("PATH", composed [InheritedSegment 0])]
        , observes "keeps reordered inherited segments as their indexes" ':' [("PATH", "a:b")] [("PATH", "b:a")] [("PATH", composed [InheritedSegment 1, InheritedSegment 0])]
        , observes
            "collapses only the first occurrence of the whole inherited sequence"
            ':'
            [("PATH", "a:b:a")]
            [("PATH", "a:b:a:b:a")]
            [("PATH", composed [InheritedValue, InheritedSegment 1, InheritedSegment 0])]
        , observes "collapses a one-segment value and matches its repetition by index" ':' [("PATH", "a")] [("PATH", "a:a")] [("PATH", composed [InheritedValue, InheritedSegment 0])]
        , observes
            "collapses the first whole sequence after an added segment and matches the rest by index"
            ':'
            [("PATH", "a:b")]
            [("PATH", "x:a:b:a:b")]
            [("PATH", composed [AddedSegment "x", InheritedValue, InheritedSegment 0, InheritedSegment 1])]
        , observes "splits only at the separator that it gets" ';' [("PATH", "/a:/b;/c")] [("PATH", "/x;/a:/b;/c")] [("PATH", composed [AddedSegment "/x", InheritedValue])]
        ]
  where
    composed :: [SearchPathItem] -> ObservedChange
    composed items = case items of
        item : rest -> ObservedComposed (item :| rest)
        [] -> ObservedSet "an example lists no item"

{- | Expects the observation of the wrapper's entries to hold exactly these changes and no removed name, given the snapshot's entries.
The test fixes the salt, and the inherited list comes from the snapshot.
-}
observes :: String -> Char -> [(String, String)] -> [(String, String)] -> [(Text, ObservedChange)] -> TestTree
observes description separator snapshot wrapper changes =
    testCase description $ do
        result <- observation separator snapshot wrapper
        result @?= Right (Observation (Map.fromList changes) Set.empty)

{- | Expects the observation of the wrapper's entries at a colon to give this failure, or these changes and the removed names, given the snapshot's entries.
The test turns each removed name into its name fingerprint under the fixed salt.
-}
observesResult :: String -> [(String, String)] -> [(String, String)] -> Either ObservationFailure ([(Text, ObservedChange)], [String]) -> TestTree
observesResult description snapshot wrapper expected =
    testCase description $ do
        salt <- fixedSalt
        result <- observation ':' snapshot wrapper
        result @?= fmap (\(changes, removed) -> Observation (Map.fromList changes) (Set.fromList (map (nameFingerprint salt) removed))) expected

-- | The observation of the wrapper's entries under the fixed salt, given the snapshot's entries.
observation :: Char -> [(String, String)] -> [(String, String)] -> IO (Either ObservationFailure Observation)
observation separator snapshot wrapper = do
    salt <- fixedSalt
    pure (observeEnvironment separator salt (inheritedOf separator salt (snapshotOf snapshot)) wrapper)

fixedSalt :: IO Salt
fixedSalt = maybe (assertFailure "expected 16 bytes to make a salt") pure (saltFromBytes (ByteString.pack [1 .. 16]))
