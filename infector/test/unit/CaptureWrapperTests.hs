{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The wrapper's pure decision: the capture file or the failure marker that it writes for one suite.
The capture names hash literal executables, whose digits come from @md5@ over the bytes that the module's rule gives.
Every environment here is synthetic, and no test reads the environment of the process.
-}
module CaptureWrapperTests (captureWrapperTests) where

import CompositionExamples (observedComposed)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Kind (Type)
import Data.List (isPrefixOf, stripPrefix)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.String (fromString)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import EnvironmentCaptureProperties (Capture (captureEntries, captureSalt, captureSeparator, captureSnapshot, captureWrapper), disjointAlphabet, genCaptureWith, plainSplit)
import Hedgehog (Gen, PropertyT, annotate, assert, cover, evalEither, evalMaybe, failure, forAll, property, withTests, (/==), (===))
import Hedgehog.Gen qualified as Gen
import Infector.Core.CaptureFile (CaptureFile (CaptureFile, captureArguments, captureExecutable, captureObservation, captureRun, captureWorkingDirectory), decodeCaptureFile, encodeCaptureFile)
import Infector.Core.CaptureProtocol (
    InheritedRejection (MalformedInheritedList),
    Salt,
    SaltRejection (MalformedSalt),
    cabalEnvironment,
    inheritedOf,
    nameFingerprint,
    renderInherited,
    runIdOf,
    saltFromBytes,
    snapshotOf,
 )
import Infector.Core.CaptureWrapper (
    CaptureDecision (WriteCapture, WriteFailureMarker),
    WrapperFailure (
        ArgumentNotUnicode,
        MissingInheritedList,
        MissingSalt,
        MissingSuiteExecutable,
        ObservationFailed,
        RejectedInheritedList,
        RejectedSalt,
        UnexpectedFailure,
        UnwritableCaptureDirectory,
        WorkingDirectoryNotUnicode
    ),
    captureDirectoryOf,
    captureName,
    decideCapture,
    failureMarkerContent,
    renderWrapperFailure,
 )
import Infector.Core.EnvironmentChange (
    Observation (Observation),
    ObservationFailure (InheritedListOfAnotherRun, InheritedListOfAnotherSeparator, NameNotUnicode, ValueNotUnicode),
    ObservedChange (ObservedSet),
    SearchPathItem (AddedSegment, InheritedValue),
 )
import Infector.Protocol.Digest (digestOf, parseDigest, renderDigest)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

captureWrapperTests :: TestTree
captureWrapperTests =
    testGroup
        "capture wrapper"
        [ testCase "writes the capture of the run id, the command, the working directory, and the observation under the executable's digits" $ do
            salt <- fixedSalt
            decided id suiteArguments suiteDirectory
                >>= (@?= WriteCapture (layoutDigits <> ".json") (encodeCaptureFile (expectedCapture salt ["--hide-successes"])))
        , testGroup
            "failures"
            [ failsWith "fails without the salt" (Map.delete "INFECTOR_CAPTURE_SALT") (layoutMarker MissingSalt)
            , failsWith "counts an empty salt as absent" (Map.insert "INFECTOR_CAPTURE_SALT" "") (layoutMarker MissingSalt)
            , failsWith "fails with a malformed salt" (Map.insert "INFECTOR_CAPTURE_SALT" "0123") (layoutMarker (RejectedSalt MalformedSalt))
            , failsWith "fails without the inherited list" (Map.delete "INFECTOR_CAPTURE_INHERITED") (layoutMarker MissingInheritedList)
            , failsWith "counts an empty inherited list as absent" (Map.insert "INFECTOR_CAPTURE_INHERITED" "") (layoutMarker MissingInheritedList)
            , failsWith "fails with the inherited list 1; as malformed" (Map.insert "INFECTOR_CAPTURE_INHERITED" "1;") (layoutMarker (RejectedInheritedList MalformedInheritedList))
            , testCase "fails with an inherited list of another salt's run" $ do
                other <- saltOf [2 .. 17]
                list <- maybe (assertFailure "expected an inherited list") pure (inheritedOf ':' other (snapshotOf snapshotEntries))
                decided (Map.insert "INFECTOR_CAPTURE_INHERITED" (renderInherited list)) suiteArguments suiteDirectory
                    >>= (@?= layoutMarker (ObservationFailed InheritedListOfAnotherRun))
            , testCase "fails with an inherited list at another separator" $ do
                salt <- fixedSalt
                list <- maybe (assertFailure "expected an inherited list") pure (inheritedOf ';' salt (snapshotOf snapshotEntries))
                decided (Map.insert "INFECTOR_CAPTURE_INHERITED" (renderInherited list)) suiteArguments suiteDirectory
                    >>= (@?= layoutMarker (ObservationFailed InheritedListOfAnotherSeparator))
            , failsWith "fails with a changed name that isn't valid Unicode" (Map.insert "NEW\xDCFF" "1") (layoutMarker (ObservationFailed NameNotUnicode))
            , failsWith "fails with a changed value that isn't valid Unicode, naming the variable" (Map.insert "NEW" "a\xDCFF") (layoutMarker (ObservationFailed (ValueNotUnicode "NEW")))
            , testCase "fails without any argument under the fixed marker name" $
                decided id [] suiteDirectory >>= (@?= WriteFailureMarker "missing-suite-executable.failure" MissingSuiteExecutable)
            , testCase "fails with an executable that isn't valid Unicode, under the digits of its code points" $
                decided id [layoutExecutable <> "\xDCFF", "--hide-successes"] suiteDirectory >>= (@?= WriteFailureMarker "ad4132ee554e06d3.failure" ArgumentNotUnicode)
            , testCase "fails with a suite argument that isn't valid Unicode" $
                decided id [layoutExecutable, "--pattern=\xDCFF"] suiteDirectory >>= (@?= layoutMarker ArgumentNotUnicode)
            , testCase "rejects the surrogate endpoints and captures the adjacent scalar values" $ do
                salt <- fixedSalt
                let capture argument = WriteCapture (layoutDigits <> ".json") (encodeCaptureFile (expectedCapture salt [argument]))
                    rejected = layoutMarker ArgumentNotUnicode
                outcomes <- traverse (\point -> decided id [layoutExecutable, [point]] suiteDirectory) "\xD7FF\xD800\xDBFF\xDC00\xDFFF\xE000"
                outcomes @?= [capture "\xD7FF", rejected, rejected, rejected, rejected, capture "\xE000"]
            , testCase "fails with a working directory that isn't valid Unicode" $
                decided id suiteArguments (suiteDirectory <> "\xDCFF") >>= (@?= layoutMarker WorkingDirectoryNotUnicode)
            ]
        , testGroup
            "mode"
            [ testCase "selects no capture directory without INFECTOR_CAPTURE_DIR" $
                captureDirectoryOf [("PATH", "/work/bin"), ("HOME", "/work/home")] @?= Nothing
            , testCase "counts an empty INFECTOR_CAPTURE_DIR as absent" $
                captureDirectoryOf [("INFECTOR_CAPTURE_DIR", ""), ("PATH", "/work/bin")] @?= Nothing
            , testCase "takes the first entry of a repeated INFECTOR_CAPTURE_DIR, so an empty first entry leaves the command-line tool" $
                captureDirectoryOf [("INFECTOR_CAPTURE_DIR", ""), ("PATH", "/work/bin"), ("INFECTOR_CAPTURE_DIR", "/work/captures")] @?= Nothing
            , testCase "takes the nonempty first entry of a repeated INFECTOR_CAPTURE_DIR" $
                captureDirectoryOf [("INFECTOR_CAPTURE_DIR", "/work/captures"), ("INFECTOR_CAPTURE_DIR", "/work/other")] @?= Just "/work/captures"
            ]
        , testGroup
            "arguments and repeated names"
            [ testCase "captures an executable without suite arguments" $ do
                salt <- fixedSalt
                decided id [layoutExecutable] suiteDirectory >>= (@?= WriteCapture (layoutDigits <> ".json") (encodeCaptureFile (expectedCapture salt [])))
            , testCase "keeps an argument with a space as one argument" $ do
                salt <- fixedSalt
                decided id [layoutExecutable, "--pattern=layout test"] suiteDirectory
                    >>= (@?= WriteCapture (layoutDigits <> ".json") (encodeCaptureFile (expectedCapture salt ["--pattern=layout test"])))
            , testCase "takes the first entry of a repeated salt" $ do
                salt <- fixedSalt
                environment <- wrapperEnvironment id
                let malformed = ("INFECTOR_CAPTURE_SALT", "0123") :: (String, String)
                [decideCapture ':' entries suiteArguments suiteDirectory | entries <- [malformed : environment, environment <> [malformed]]]
                    @?= [layoutMarker (RejectedSalt MalformedSalt), WriteCapture (layoutDigits <> ".json") (encodeCaptureFile (expectedCapture salt ["--hide-successes"]))]
            ]
        , testGroup
            "failure lines"
            [ testCase "renders each failure as its code, and a value failure with the variable's name" $
                [(failure', renderWrapperFailure failure') | (failure', _) <- renderings] @?= renderings
            , testCase "writes the failure's line and one line feed in UTF-8 as the marker's content" $
                failureMarkerContent (ObservationFailed (ValueNotUnicode "ÉTAT")) @?= encodeUtf8 "value-not-unicode ÉTAT\n"
            , testCase "renders the code alone for a variable whose name holds a control character, so the line never breaks" $
                [(name, renderWrapperFailure (ObservationFailed (ValueNotUnicode name)), failureMarkerContent (ObservationFailed (ValueNotUnicode name))) | name <- controlNames]
                    @?= [(name, "value-not-unicode", "value-not-unicode\n") | name <- controlNames]
            , testCase "renders the code alone for a name with a format, separator, private-use, or unassigned character, so the line never reorders" $
                [(name, renderWrapperFailure (ObservationFailed (ValueNotUnicode name)), failureMarkerContent (ObservationFailed (ValueNotUnicode name))) | name <- unsafeNames]
                    @?= [(name, "value-not-unicode", "value-not-unicode\n") | name <- unsafeNames]
            , testCase "names a capture by the digits of the executable's code points in UTF-8, lone surrogates included" $
                map captureName [layoutExecutable, layoutExecutable <> "\xDCFF"] @?= [layoutDigits, "ad4132ee554e06d3"]
            , testCase "hashes the UTF-8 bytes on both sides of every encoding width boundary" $ do
                let executables = [layoutExecutable <> [point] | point <- "\x7F\x80\x7FF\x800\xFFFF\x10000\x10FFFF"]
                map captureName executables @?= map (Text.unpack . renderDigest . digestOf . encodeUtf8 . Text.pack) executables
            ]
        , testProperty "writes no inherited segment into a capture, a failure's line, or a marker" (withTests 400 (property noInheritedSegment))
        ]
  where
    -- Names with a line feed, a tab, a carriage return, a NUL, a delete, and a C1 control character.
    controlNames :: [Text]
    controlNames = ["BAD\nNAME", "TAB\tNAME", "RETURN\rNAME", "\NULNAME", "DELETE\DELNAME", "NEXT\x85NAME"]

    {- One name for each other category that leaves the code alone.
    The category Cf comes twice, as a left-to-right mark and a right-to-left override, and Zl, Zp, Co, and Cn follow.
    The name for Cn holds a noncharacter, which no version of Unicode assigns, so the name stays unassigned.
    A text can't hold a lone surrogate, the category Cs, so no name here holds one.
    -}
    unsafeNames :: [Text]
    unsafeNames = ["MARK\x200ENAME", "OVERRIDE\x202ENAME", "LINE\x2028NAME", "PARAGRAPH\x2029NAME", "PRIVATE\xE000NAME", "UNASSIGNED\xFFFFNAME"]

    renderings :: [(WrapperFailure, Text)]
    renderings =
        [ (MissingSalt, "missing-salt")
        , (RejectedSalt MalformedSalt, "malformed-salt")
        , (MissingInheritedList, "missing-inherited-list")
        , (RejectedInheritedList MalformedInheritedList, "malformed-inherited-list")
        , (MissingSuiteExecutable, "missing-suite-executable")
        , (ArgumentNotUnicode, "argument-not-unicode")
        , (WorkingDirectoryNotUnicode, "working-directory-not-unicode")
        , (ObservationFailed NameNotUnicode, "name-not-unicode")
        , (ObservationFailed (ValueNotUnicode "NEW"), "value-not-unicode NEW")
        , (ObservationFailed InheritedListOfAnotherRun, "inherited-list-of-another-run")
        , (ObservationFailed InheritedListOfAnotherSeparator, "inherited-list-of-another-separator")
        , (UnwritableCaptureDirectory, "unwritable-capture-directory")
        , (UnexpectedFailure, "unexpected-failure")
        ]

-- | The parent's environment, from which cabal's environment comes.
snapshotEntries :: [(String, String)]
snapshotEntries = [("PATH", "/work/bin:/usr/bin"), ("HOME", "/work/home"), ("OLD", "1")]

{- | The wrapper's environment: cabal's environment with an added variable, a prepended segment, and a removed variable, then this edit.
The fixed salt and the capture directory @/work/captures@ make cabal's environment.
-}
wrapperEnvironment :: (Map String String -> Map String String) -> IO [(String, String)]
wrapperEnvironment edit = do
    salt <- fixedSalt
    cabal <- either (\problem -> assertFailure ("expected cabal's environment, but got " <> show problem)) pure (cabalEnvironment ':' salt "/work/captures" (snapshotOf snapshotEntries))
    pure (Map.toList (edit (Map.insert "HASKELL_DIST_DIR" "/work/layout/dist" (Map.adjust ("/work/layout/bin:" <>) "PATH" (Map.delete "OLD" cabal)))))

-- | The decision at a colon for these arguments and this working directory under the wrapper's environment after this edit.
decided :: (Map String String -> Map String String) -> [String] -> FilePath -> IO CaptureDecision
decided edit arguments directory = do
    environment <- wrapperEnvironment edit
    pure (decideCapture ':' environment arguments directory)

-- | Expects the decision for the wrapper's environment after this edit, with the suite's arguments and working directory.
failsWith :: String -> (Map String String -> Map String String) -> CaptureDecision -> TestTree
failsWith description edit expected = testCase description (decided edit suiteArguments suiteDirectory >>= (@?= expected))

-- | The capture that the wrapper writes for the example environment, with these suite arguments.
expectedCapture :: Salt -> [String] -> CaptureFile
expectedCapture salt arguments =
    CaptureFile
        { captureRun = runIdOf salt
        , captureExecutable = Text.pack layoutExecutable
        , captureArguments = map Text.pack arguments
        , captureWorkingDirectory = Text.pack suiteDirectory
        , captureObservation =
            Observation
                (Map.fromList [("HASKELL_DIST_DIR", ObservedSet "/work/layout/dist"), ("PATH", observedComposed (AddedSegment "/work/layout/bin" :| [InheritedValue]))])
                (Set.singleton (nameFingerprint salt "OLD"))
        }

-- | The marker of this failure under the example executable's digits.
layoutMarker :: WrapperFailure -> CaptureDecision
layoutMarker = WriteFailureMarker (layoutDigits <> ".failure")

layoutExecutable :: String
layoutExecutable = "/work/layout/layout-test"

-- | The first 16 digits that @md5@ prints for the bytes of the example executable.
layoutDigits :: String
layoutDigits = "4b9036e93e73be10"

suiteArguments :: [String]
suiteArguments = [layoutExecutable, "--hide-successes"]

suiteDirectory :: FilePath
suiteDirectory = "/work/layout"

fixedSalt :: IO Salt
fixedSalt = saltOf [1 .. 16]

saltOf :: [Integer] -> IO Salt
saltOf bytes = maybe (assertFailure "expected 16 bytes to make a salt") pure (saltFromBytes (ByteString.pack (map fromInteger bytes)))

-- | One defect of the wrapper's input, or none.
type Defect :: Type
data Defect
    = NoDefect
    | DropSalt
    | EmptySalt
    | MalformSalt
    | DropInheritedList
    | EmptyInheritedList
    | MalformInheritedList
    | ListOfAnotherRun
    | ListAtAnotherSeparator
    | NoArgument
    | ArgumentWithSurrogate
    | DirectoryWithSurrogate
    | NameWithSurrogate
    | ValueWithSurrogate
    deriving stock (Bounded, Enum, Eq, Show)

{- | For a generated snapshot, generated changes of cabal, and one generated defect, the outcome follows the defect.
A capture holds no inherited segment, and neither does a failure's line or its marker.
The inherited segments come from uppercase letters that no code, name, digit, or path of the example holds, so a search finds one exactly when the output holds inherited text.
Each defect that can carry text puts an inherited segment into the offending input, so a failure that quoted its input would show it.
-}
noInheritedSegment :: PropertyT IO ()
noInheritedSegment = do
    capture <- genCaptureWith disjointAlphabet
    defect <- forAll (Gen.enumBounded :: Gen Defect)
    mapM_ (\each -> cover 3 (fromString (show each)) (defect == each)) [minBound .. maxBound]
    other <- evalMaybe (saltFromBytes (ByteString.pack [2 .. 17]))
    let separator = captureSeparator capture
        segments = [segment | value <- Map.elems (captureSnapshot capture), segment <- plainSplit separator value, not (null segment)]
        bait = case segments of
            segment : _ -> segment
            [] -> "QRST"
        environment = captureWrapper capture
        foreignList = maybe "" renderInherited (inheritedOf separator other (snapshotOf (captureEntries capture)))
        otherSeparatorList = maybe "" renderInherited (inheritedOf (if separator == ':' then ';' else ':') (captureSalt capture) (snapshotOf (captureEntries capture)))
        (entries, arguments, directory) = case defect of
            NoDefect -> (environment, suiteArguments, suiteDirectory)
            DropSalt -> (Map.delete "INFECTOR_CAPTURE_SALT" environment, suiteArguments, suiteDirectory)
            EmptySalt -> (Map.insert "INFECTOR_CAPTURE_SALT" "" environment, suiteArguments, suiteDirectory)
            MalformSalt -> (Map.insert "INFECTOR_CAPTURE_SALT" bait environment, suiteArguments, suiteDirectory)
            DropInheritedList -> (Map.delete "INFECTOR_CAPTURE_INHERITED" environment, suiteArguments, suiteDirectory)
            EmptyInheritedList -> (Map.insert "INFECTOR_CAPTURE_INHERITED" "" environment, suiteArguments, suiteDirectory)
            MalformInheritedList -> (Map.insert "INFECTOR_CAPTURE_INHERITED" ("1;" <> bait) environment, suiteArguments, suiteDirectory)
            ListOfAnotherRun -> (Map.insert "INFECTOR_CAPTURE_INHERITED" foreignList environment, suiteArguments, suiteDirectory)
            ListAtAnotherSeparator -> (Map.insert "INFECTOR_CAPTURE_INHERITED" otherSeparatorList environment, suiteArguments, suiteDirectory)
            NoArgument -> (environment, [], suiteDirectory)
            ArgumentWithSurrogate -> (environment, [layoutExecutable, "--pattern=" <> bait <> "\xDCFF"], suiteDirectory)
            DirectoryWithSurrogate -> (environment, suiteArguments, "/work/" <> bait <> "\xDCFF")
            NameWithSurrogate -> (Map.insert ("new_" <> bait <> "\xDCFF") "1" environment, suiteArguments, suiteDirectory)
            ValueWithSurrogate -> (surrogateValue bait environment, suiteArguments, suiteDirectory)
        leaks :: ByteString -> [String]
        leaks bytes = [segment | segment <- segments, encodeUtf8 (Text.pack segment) `ByteString.isInfixOf` bytes]
    case decideCapture separator (Map.toList entries) arguments directory of
        WriteCapture name bytes -> do
            defect === NoDefect
            _ <- evalEither (decodeCaptureFile bytes)
            digitsOf ".json" name
            leaks bytes === []
        WriteFailureMarker name failure' -> do
            defect /== NoDefect
            failure' /== UnwritableCaptureDirectory
            failure' /== UnexpectedFailure
            if defect == NoArgument then name === "missing-suite-executable.failure" else digitsOf ".failure" name
            let line = renderWrapperFailure failure'
            assert (not (Text.any (== '\n') line))
            leaks (encodeUtf8 line) === []
            leaks (failureMarkerContent failure') === []
  where
    -- A lone surrogate before the value of the first variable that isn't infector's, or a new variable that holds one before the bait.
    surrogateValue :: String -> Map String String -> Map String String
    surrogateValue bait environment = case [name | name <- Map.keys environment, not ("INFECTOR_" `isPrefixOf` name)] of
        name : _ -> Map.adjust ('\xDCFF' :) name environment
        [] -> Map.insert "new_first" ('\xDCFF' : bait) environment

    digitsOf :: String -> FilePath -> PropertyT IO ()
    digitsOf suffix name = case reverse <$> stripPrefix (reverse suffix) (reverse name) of
        Just digits | Right _ <- parseDigest (Text.pack digits) -> pure ()
        _ -> annotate ("expected 16 lowercase hexadecimal digits and " <> suffix <> ", but got " <> name) >> failure
