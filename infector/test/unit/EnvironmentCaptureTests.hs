{-# LANGUAGE OverloadedStrings #-}

{- | The wrapper's observation of what cabal changed, and the parent's resolution of a capture into a suite's environment.
Every environment here is synthetic, and no test reads the environment of the process.
-}
module EnvironmentCaptureTests (environmentCaptureTests) where

import CompositionExamples (composedOf, observedComposed)
import Data.ByteString qualified as ByteString
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Infector.Core.CaptureProtocol (RunId, Salt, inheritedOf, nameFingerprint, runIdOf, saltFromBytes, snapshotOf)
import Infector.Core.EnvironmentChange (
    CompositionDefect (NegativeIndex, NoInheritedItem, NoItem),
    Observation (Observation),
    ObservationFailure (InheritedListOfAnotherRun, InheritedListOfAnotherSeparator, NameNotUnicode, ValueNotUnicode),
    ObservedChange (ObservedSet),
    Resolution (resolvedChanges, resolvedEnvironment),
    ResolutionFailure (ComposedNotInherited, InfectorNameChanged, RemovedNameAlsoChanged, RemovedNameNotUnicode, SegmentOutOfRange, StaleCapture, UnknownRemovedName),
    SearchPathItem (AddedSegment, InheritedSegment, InheritedValue),
    VariableChange (Removed, SetTo),
    composition,
    compositionItems,
    observeEnvironment,
    resolveObservation,
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

environmentCaptureTests :: TestTree
environmentCaptureTests =
    testGroup
        "environment capture"
        [ testCase "accepts a composition with an inherited item and nonnegative indexes, and refuses every other list with its defect" $
            [(items, toList . compositionItems <$> composition items) | (items, _) <- compositions] @?= compositions
        , observationTests
        , testGroup
            "inherited list of another campaign"
            [ testCase "refuses a list under another salt's run id, under which every variable would look added" $ do
                salt <- fixedSalt
                other <- maybe (assertFailure "expected 16 bytes to make a salt") pure (saltFromBytes (ByteString.pack [2 .. 17]))
                inherited <- maybe (assertFailure "expected an inherited list") pure (inheritedOf ':' other (snapshotOf [("PATH", "/bin"), ("HOME", "/work/home")]))
                observeEnvironment ':' salt inherited [("PATH", "/x:/bin"), ("HOME", "/work/home")] @?= Left InheritedListOfAnotherRun
            , testCase "refuses a list at another separator, at which the segments of a search path would stop matching" $ do
                salt <- fixedSalt
                inherited <- maybe (assertFailure "expected an inherited list") pure (inheritedOf ';' salt (snapshotOf [("PATH", "/a:/b")]))
                observeEnvironment ':' salt inherited [("PATH", "/x:/a:/b")] @?= Left InheritedListOfAnotherSeparator
            ]
        , testGroup
            "removal"
            [ observesResult "removes an inherited name that the wrapper's environment lacks, as its name fingerprint" [("OLD", "1"), ("PATH", "/bin")] [("PATH", "/bin")] (Right ([], ["OLD"]))
            , observesResult "removes an inherited name with the empty value" [("EMPTY", ""), ("PATH", "/bin")] [("PATH", "/bin")] (Right ([], ["EMPTY"]))
            , observesResult "removes one name and sets another in the same observation" [("OLD", "1")] [("NEW", "2")] (Right ([("NEW", ObservedSet "2")], ["OLD"]))
            ]
        , testGroup
            "valid Unicode"
            [ observesResult "refuses a set value with a lone surrogate, naming the variable alone" [("PATH", "/bin")] [("PATH", "/bin"), ("NEW", "a\xD800")] (Left (ValueNotUnicode "NEW"))
            , observesResult "refuses a name with a lone surrogate without naming it" [("PATH", "/bin")] [("PATH", "/bin"), ("NEW\xDC00", "1")] (Left NameNotUnicode)
            , observesResult "refuses an added segment with a lone surrogate, naming the variable alone" [("PATH", "/bin")] [("PATH", "/x\xD800:/bin")] (Left (ValueNotUnicode "PATH"))
            , observesResult "refuses an added segment with a lone surrogate after the whole inherited run, naming the variable alone" [("PATH", "/bin")] [("PATH", "/bin:/x\xD800")] (Left (ValueNotUnicode "PATH"))
            , observesResult
                "refuses an added segment with a lone surrogate in a value without the whole inherited run, naming the variable alone"
                [("PATH", "/a:/b")]
                [("PATH", "/b:/x\xD800")]
                (Left (ValueNotUnicode "PATH"))
            , observesResult "accepts a lone surrogate in the value of an unchanged variable, which stays off the disk" [("ODD", "a\xD800")] [("ODD", "a\xD800"), ("NEW", "1")] (Right ([("NEW", ObservedSet "1")], []))
            , observesResult
                "accepts a lone surrogate in an inherited segment, which the capture names by its place"
                [("PATH", "a\xD800:/bin")]
                [("PATH", "/x:a\xD800:/bin")]
                (Right ([("PATH", observedComposed (AddedSegment "/x" :| [InheritedValue]))], []))
            , observesResult "accepts a removed name with a lone surrogate, which the capture writes as its fingerprint" [("OLD\xD800", "1")] [] (Right ([], ["OLD\xD800"]))
            , observesResult "refuses an inherited name with a lone surrogate whose variable is composed, without naming it" [("PATH\xD800", "/bin")] [("PATH\xD800", "/x:/bin")] (Left NameNotUnicode)
            , observesResult
                "accepts an inherited name with a lone surrogate whose variable stays unchanged, since the name stays off the disk"
                [("ODD\xD800", "1")]
                [("ODD\xD800", "1"), ("NEW", "1")]
                (Right ([("NEW", ObservedSet "1")], []))
            , observesResult
                "skips a name of infector with a lone surrogate in its name or in its value"
                [("PATH", "/bin")]
                [("PATH", "/bin"), ("INFECTOR_ODD\xD800", "1"), ("INFECTOR_OTHER", "a\xDC00"), ("NEW", "1")]
                (Right ([("NEW", ObservedSet "1")], []))
            , observesResult
                "checks a name before its value, so a name and a value with lone surrogates fail without naming the variable"
                [("PATH", "/bin")]
                [("PATH", "/bin"), ("NEW\xD800", "a\xDC00")]
                (Left NameNotUnicode)
            ]
        , testGroup
            "limits"
            [ observesResult
                "writes a segment copied from another variable as added text"
                [("FIRST", "/copied"), ("SECOND", "/own")]
                [("FIRST", "/copied"), ("SECOND", "/copied:/own")]
                (Right ([("SECOND", observedComposed (AddedSegment "/copied" :| [InheritedValue]))], []))
            , observesResult
                "writes inherited text inside a longer new segment as added text"
                [("PATH", "/inherited:/kept")]
                [("PATH", "/inherited/longer:/kept")]
                (Right ([("PATH", observedComposed (AddedSegment "/inherited/longer" :| [InheritedSegment 1]))], []))
            ]
        , resolutionTests
        ]

-- | The changes and the suite's environment that the parent resolves from a capture, and the resolution's refusals.
resolutionTests :: TestTree
resolutionTests =
    testGroup
        "resolution"
        [ resolves
            "applies a set value, a composition, and a removal, and keeps an unchanged variable"
            ':'
            [("PATH", "/a:/b"), ("HOME", "/work/home"), ("OLD", "1")]
            ([("NEW", ObservedSet "/work/new"), ("PATH", observedComposed (AddedSegment "/x" :| [InheritedValue]))], ["OLD"])
            (Right ([("NEW", SetTo "/work/new"), ("OLD", Removed), ("PATH", composedOf (AddedSegment "/x" :| [InheritedValue]))], [("HOME", "/work/home"), ("NEW", "/work/new"), ("PATH", "/x:/a:/b")]))
        , resolves
            "takes inherited segments by their indexes, in the order of the items"
            ':'
            [("PATH", "/a:/b:/c")]
            ([("PATH", observedComposed (InheritedSegment 2 :| [AddedSegment "/x", InheritedSegment 0]))], [])
            (Right ([("PATH", composedOf (InheritedSegment 2 :| [AddedSegment "/x", InheritedSegment 0]))], [("PATH", "/c:/x:/a")]))
        , resolves
            "takes every segment of an inherited value with repeated segments"
            ':'
            [("PATH", "a:b:a")]
            ([("PATH", observedComposed (AddedSegment "x" :| [InheritedValue]))], [])
            (Right ([("PATH", composedOf (AddedSegment "x" :| [InheritedValue]))], [("PATH", "x:a:b:a")]))
        , resolves
            "takes the one empty segment of an inherited empty value"
            ':'
            [("EMPTY", ""), ("ALSO_EMPTY", "")]
            ([("EMPTY", observedComposed (AddedSegment "a" :| [InheritedValue])), ("ALSO_EMPTY", observedComposed (InheritedSegment 0 :| []))], [])
            (Right ([("ALSO_EMPTY", composedOf (InheritedSegment 0 :| [])), ("EMPTY", composedOf (AddedSegment "a" :| [InheritedValue]))], [("ALSO_EMPTY", ""), ("EMPTY", "a:")]))
        , resolves
            "replaces an inherited value with a set value"
            ':'
            [("HOME", "/work/home")]
            ([("HOME", ObservedSet "/work/other")], [])
            (Right ([("HOME", SetTo "/work/other")], [("HOME", "/work/other")]))
        , resolves "sets a variable over a snapshot without variables" ':' [] ([("NEW", ObservedSet "1")], []) (Right ([("NEW", SetTo "1")], [("NEW", "1")]))
        , resolves
            "joins the items with the separator that it gets"
            ';'
            [("PATH", "/a:/b;/c")]
            ([("PATH", observedComposed (AddedSegment "/x" :| [InheritedValue]))], [])
            (Right ([("PATH", composedOf (AddedSegment "/x" :| [InheritedValue]))], [("PATH", "/x;/a:/b;/c")]))
        , testCase "refuses a capture whose run id belongs to another salt as stale" $ do
            salt <- fixedSalt
            other <- maybe (assertFailure "expected 16 bytes to make a salt") pure (saltFromBytes (ByteString.pack [2 .. 17]))
            resolved ':' salt [("PATH", "/bin")] (runIdOf other) (Observation (Map.fromList [("NEW", ObservedSet "1")]) Set.empty) @?= Left StaleCapture
        , testCase "refuses a removed fingerprint that no variable of the snapshot has" $ do
            salt <- fixedSalt
            resolved ':' salt [("PATH", "/bin")] (runIdOf salt) (Observation Map.empty (Set.singleton (nameFingerprint salt "MISSING")))
                @?= Left (UnknownRemovedName (nameFingerprint salt "MISSING"))
        , testCase "refuses a removed name that isn't valid Unicode, since the report keys its changes by text" $ do
            salt <- fixedSalt
            resolved ':' salt [("OLD\xD800", "1")] (runIdOf salt) (Observation Map.empty (Set.singleton (nameFingerprint salt "OLD\xD800")))
                @?= Left (RemovedNameNotUnicode (nameFingerprint salt "OLD\xD800"))
        , resolves
            "refuses an index past the inherited segments"
            ':'
            [("PATH", "/a:/b")]
            ([("PATH", observedComposed (AddedSegment "/x" :| [InheritedSegment 2]))], [])
            (Left (SegmentOutOfRange "PATH" 2))
        , resolves "refuses an index past the one segment of an inherited empty value" ':' [("EMPTY", "")] ([("EMPTY", observedComposed (InheritedSegment 1 :| []))], []) (Left (SegmentOutOfRange "EMPTY" 1))
        , resolves "refuses a composed variable that the snapshot lacks" ':' [("PATH", "/bin")] ([("NEW", observedComposed (AddedSegment "/x" :| [InheritedValue]))], []) (Left (ComposedNotInherited "NEW"))
        , resolves
            "refuses a set name that starts with INFECTOR_, which no wrapper writes"
            ':'
            [("PATH", "/bin")]
            ([("INFECTOR_ACTIVE", ObservedSet "1"), ("NEW", ObservedSet "2")], [])
            (Left (InfectorNameChanged "INFECTOR_ACTIVE"))
        , testCase "refuses a composed name that starts with INFECTOR_ with either failure, since the snapshot lacks every such name too" $ do
            salt <- fixedSalt
            let result = resolved ':' salt [("PATH", "/bin")] (runIdOf salt) (Observation (Map.singleton "INFECTOR_PATH" (observedComposed (AddedSegment "/x" :| [InheritedValue]))) Set.empty)
            case result of
                Left (InfectorNameChanged "INFECTOR_PATH") -> pure ()
                Left (ComposedNotInherited "INFECTOR_PATH") -> pure ()
                _ -> assertFailure ("expected a failure for the changed name INFECTOR_PATH, but got " <> show result)
        , testCase "refuses a removed name that the same observation also sets, which no wrapper writes" $ do
            salt <- fixedSalt
            resolved ':' salt [("OLD", "1")] (runIdOf salt) (Observation (Map.singleton "OLD" (ObservedSet "2")) (Set.singleton (nameFingerprint salt "OLD")))
                @?= Left (RemovedNameAlsoChanged (nameFingerprint salt "OLD"))
        , testCase "refuses a removed name that the same observation also composes, which no wrapper writes" $ do
            salt <- fixedSalt
            resolved ':' salt [("PATH", "/bin")] (runIdOf salt) (Observation (Map.singleton "PATH" (observedComposed (AddedSegment "/x" :| [InheritedValue]))) (Set.singleton (nameFingerprint salt "PATH")))
                @?= Left (RemovedNameAlsoChanged (nameFingerprint salt "PATH"))
        ]

{- | Expects the resolution of an observation of the fixed salt's campaign to give this failure or these changes and this environment, given the snapshot's entries.
The observation holds these changes and the name fingerprints of these removed names.
-}
resolves :: String -> Char -> [(String, String)] -> ([(Text, ObservedChange)], [String]) -> Either ResolutionFailure ([(Text, VariableChange)], [(String, String)]) -> TestTree
resolves description separator snapshot (changes, removed) expected =
    testCase description $ do
        salt <- fixedSalt
        let observed = Observation (Map.fromList changes) (Set.fromList (map (nameFingerprint salt) removed))
        resolved separator salt snapshot (runIdOf salt) observed @?= expected

-- | The changes and the environment of a resolution, as lists, since a resolution has no 'Show' instance.
resolved :: Char -> Salt -> [(String, String)] -> RunId -> Observation -> Either ResolutionFailure ([(Text, VariableChange)], [(String, String)])
resolved separator salt snapshot run observed =
    fmap (\resolution -> (Map.toList (resolvedChanges resolution), Map.toList (resolvedEnvironment resolution))) (resolveObservation separator salt (snapshotOf snapshot) run observed)

-- | Lists of items and what the checked constructor gives for each: the items of the composition, or its defect.
compositions :: [([SearchPathItem], Either CompositionDefect [SearchPathItem])]
compositions =
    [ ([AddedSegment "/x", InheritedValue], Right [AddedSegment "/x", InheritedValue])
    , ([InheritedSegment 0], Right [InheritedSegment 0])
    , ([InheritedValue, AddedSegment "/x", InheritedSegment 2], Right [InheritedValue, AddedSegment "/x", InheritedSegment 2])
    , ([], Left NoItem)
    , ([AddedSegment "/x"], Left NoInheritedItem)
    , ([AddedSegment "/x", AddedSegment "/y"], Left NoInheritedItem)
    , ([InheritedValue, InheritedSegment (-1)], Left (NegativeIndex 1))
    , ([InheritedSegment 0, InheritedSegment (-2), AddedSegment "/x", InheritedSegment (-3)], Left (NegativeIndex 1))
    ]

{- | The observation of a snapshot's variables after cabal changed them.
Repeated segments get examples of their own, since the whole inherited sequence collapses only at its first occurrence.
-}
observationTests :: TestTree
observationTests =
    testGroup
        "observation"
        [ observes "leaves an unchanged variable out, beside a changed one" ':' [("HOME", "/work/home"), ("PATH", "/bin")] [("HOME", "/work/home"), ("PATH", "/x:/bin")] [("PATH", composed [AddedSegment "/x", InheritedValue])]
        , observes "sets a variable that isn't inherited to its value" ':' [("PATH", "/bin")] [("PATH", "/bin"), ("NEW", "/work/new")] [("NEW", ObservedSet "/work/new")]
        , observes
            "leaves every name that starts with INFECTOR_ out, inherited or not"
            ':'
            [("PATH", "/bin")]
            [("PATH", "/bin"), ("INFECTOR_CAPTURE_DIR", "/work/captures"), ("INFECTOR_ACTIVE", "x"), ("NEW", "1")]
            [("NEW", ObservedSet "1")]
        , observes "keeps the first entry of a repeated name" ':' [("PATH", "/bin")] [("PATH", "/bin"), ("NEW", "first"), ("NEW", "second")] [("NEW", ObservedSet "first")]
        , observes
            "keeps the first entry of a repeated inherited name, whose later entry would match the record"
            ':'
            [("PATH", "/bin")]
            [("PATH", "/x:/bin"), ("PATH", "/bin")]
            [("PATH", composed [AddedSegment "/x", InheritedValue])]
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
        item : rest -> observedComposed (item :| rest)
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
    inherited <- maybe (assertFailure "expected the snapshot of an example to have an inherited list") pure (inheritedOf separator salt (snapshotOf snapshot))
    pure (observeEnvironment separator salt inherited wrapper)

fixedSalt :: IO Salt
fixedSalt = maybe (assertFailure "expected 16 bytes to make a salt") pure (saltFromBytes (ByteString.pack [1 .. 16]))
