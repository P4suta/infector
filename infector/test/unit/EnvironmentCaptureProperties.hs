{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Properties of the capture over generated environments and generated changes of cabal.
Each property starts the protocol's path at the parent's snapshot and cabal's environment and applies the changes.
The wrapper then reads its own environment and observes it, and a property ends at the observation, the resolution, or the capture file.
The expectations come from the snapshot and the wrapper's environment alone, with the test's own splitting, and never from the changes that ran.
Every environment here is synthetic, and no test reads the environment of the process.
-}
module EnvironmentCaptureProperties (
    environmentCaptureProperties,
    Capture (..),
    genCaptureWith,
    disjointAlphabet,
    plainSplit,
) where

import Data.ByteString qualified as ByteString
import Data.Foldable (toList)
import Data.Kind (Type)
import Data.List (intercalate, isPrefixOf)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Hedgehog (Gen, LabelName, PropertyT, cover, evalEither, evalMaybe, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Infector.Core.CaptureFile (CaptureFile (CaptureFile), decodeCaptureFile, encodeCaptureFile)
import Infector.Core.CaptureProtocol (
    Salt,
    cabalEnvironment,
    nameFingerprint,
    parseInherited,
    parseSalt,
    runIdOf,
    saltFromBytes,
    snapshotOf,
 )
import Infector.Core.EnvironmentChange (
    Observation (observedChanges, observedRemoved),
    ObservedChange (ObservedComposed, ObservedSet),
    Resolution (resolvedChanges, resolvedEnvironment),
    SearchPathItem (AddedSegment, InheritedSegment, InheritedValue),
    VariableChange (Removed),
    composition,
    compositionItems,
    observeEnvironment,
    resolveObservation,
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

environmentCaptureProperties :: TestTree
environmentCaptureProperties =
    testGroup
        "environment capture properties"
        [ testProperty "accepts exactly the item lists with an inherited item and no negative index, and gives their items back" $ property $ do
            items <- forAll (Gen.list (Range.constant 0 5) genAnyItem)
            let inherited = not (all isAdded items)
                negative = any hasNegativeIndex items
            cover 10 "the list has no inherited item" (not inherited)
            cover 10 "the list has a negative index" negative
            cover 10 "the list is a composition" (inherited && not negative)
            either (const Nothing) (Just . toList . compositionItems) (composition items) === if inherited && not negative then Just items else Nothing
        , testProperty "resolves the observation of every change into the wrapper's environment without its names of infector" $ property $ do
            capture <- genCapture
            resolution <- evalEither (resolve capture)
            Map.toList (resolvedEnvironment resolution) === Map.toList (withoutInfector (captureWrapper capture))
        , testProperty "writes exactly the changed variables, composes only with an inherited item, and sets every variable that isn't inherited" $ property $ do
            capture <- genCapture
            observation <- evalEither (observe capture)
            let names = Map.keys (withoutInfector (captureWrapper capture))
                changes = observedChanges observation
                written name = Map.member (Text.pack name) changes
                changed name = Map.lookup name (captureSnapshot capture) /= Map.lookup name (captureWrapper capture)
            [(name, written name) | name <- names] === [(name, changed name) | name <- names]
            [name | (name, ObservedComposed items) <- Map.toList changes, all isAdded (compositionItems items)] === []
            [name | (name, ObservedComposed _) <- Map.toList changes, not (Map.member (Text.unpack name) (captureSnapshot capture))] === []
        , testProperty "removes exactly the inherited names that the wrapper's environment lacks, and the resolution deletes exactly those" $ property $ do
            capture <- genCapture
            let missing = [name | name <- Map.keys (captureSnapshot capture), not (Map.member name (captureWrapper capture))]
            cover 5 "the wrapper's environment lacks an inherited name" (not (null missing))
            observation <- evalEither (observe capture)
            observedRemoved observation === Set.fromList (map (nameFingerprint (captureSalt capture)) missing)
            resolution <- evalEither (resolve capture)
            [name | (name, Removed) <- Map.toList (resolvedChanges resolution)] === map Text.pack missing
        , testProperty "writes no segment of a variable's inherited value as added text or in a set value under that variable's name" $ property $ do
            capture <- genCapture
            observation <- evalEither (observe capture)
            let separator = captureSeparator capture
                inheritedSegments :: Text -> [String]
                inheritedSegments name = maybe [] (plainSplit separator) (Map.lookup (Text.unpack name) (captureSnapshot capture))
                writtenSegments :: ObservedChange -> [String]
                writtenSegments change = case change of
                    ObservedSet value -> plainSplit separator (Text.unpack value)
                    ObservedComposed items -> [Text.unpack segment | AddedSegment segment <- toList (compositionItems items)]
            [(name, segment) | (name, change) <- Map.toList (observedChanges observation), segment <- writtenSegments change, segment `elem` inheritedSegments name] === []
        , testProperty "writes no inherited segment into the capture file, whose bytes read back as the capture" $ property $ do
            capture <- genCaptureWith disjointAlphabet
            observation <- evalEither (observe capture)
            let file = CaptureFile (runIdOf (captureSalt capture)) "/work/layout/layout-test" ["--hide-successes"] "/work/layout" observation
                bytes = encodeCaptureFile file
                inherited = Set.fromList [segment | value <- Map.elems (captureSnapshot capture), segment <- plainSplit (captureSeparator capture) value, not (null segment)]
            decodeCaptureFile bytes === Right file
            [segment | segment <- Set.toList inherited, encodeUtf8 (Text.pack segment) `ByteString.isInfixOf` bytes] === []
        ]
  where
    isAdded :: SearchPathItem -> Bool
    isAdded item = case item of
        AddedSegment _ -> True
        _ -> False

    hasNegativeIndex :: SearchPathItem -> Bool
    hasNegativeIndex item = case item of
        InheritedSegment index -> index < 0
        _ -> False

    -- Any item, often with a negative index.
    genAnyItem :: Gen SearchPathItem
    genAnyItem = Gen.frequency [(2, AddedSegment <$> Gen.element ["/x", "/y", ""]), (2, InheritedSegment <$> Gen.int (Range.constant (-2) 3)), (1, pure InheritedValue)]

-- | One run of the protocol's path: the salt, the separator, the snapshot, and the wrapper's environment after cabal's changes.
type Capture :: Type
data Capture = Capture
    { captureSalt :: Salt
    , captureSeparator :: Char
    , captureEntries :: [(String, String)]
    -- ^ The parent's environment, from which it takes its snapshot.
    , captureSnapshot :: Map String String
    -- ^ The variables of that snapshot, as the test computes them.
    , captureWrapper :: Map String String
    }

{- | The names and the text that a generated capture draws from.
The inherited names come with inherited values, and the changes draw new names, new values, and added segments.
-}
type Alphabet :: Type
data Alphabet = Alphabet
    { inheritedNamePool :: [String]
    , newNamePool :: [String]
    , inheritedSegment :: Gen String
    , addedSegment :: Gen String
    }

-- | Names and segments that overlap, with repeated segments, the empty segment, and other text.
mixedAlphabet :: Alphabet
mixedAlphabet = Alphabet{inheritedNamePool = inheritedNames, newNamePool = newNames, inheritedSegment = genSegment, addedSegment = genSegment}

{- | Inherited segments of uppercase letters from @G@ to @Z@, which no added segment, name, key, digest, or path of the capture file holds.
A search of the file's bytes for an inherited segment thus finds one exactly when the file holds inherited text.
Under an inherited variable's name, the capture must never hold that variable's inherited value or one of its segments.
These disjoint alphabets turn that rule into the search.
-}
disjointAlphabet :: Alphabet
disjointAlphabet =
    Alphabet
        { inheritedNamePool = ["path", "home", "data_dirs", "empty", "library_path"]
        , newNamePool = ["new_first", "new_second", "home"]
        , inheritedSegment = Gen.frequency [(4, Gen.element ["G", "HJ", "KLM", "QRST"]), (1, pure ""), (1, Gen.string (Range.linear 1 4) (Gen.element ['G' .. 'Z']))]
        , addedSegment = Gen.frequency [(4, Gen.element ["/x", "/y", "/x/y"]), (1, Gen.string (Range.linear 1 4) (Gen.element (['a' .. 'z'] <> "/._-")))]
        }

-- | A capture from the mixed alphabet.
genCapture :: PropertyT IO Capture
genCapture = genCaptureWith mixedAlphabet

{- | A generated snapshot and a generated sequence of changes of cabal's environment.
The snapshot often holds repeated segments, empty segments, and the empty value.
-}
genCaptureWith :: Alphabet -> PropertyT IO Capture
genCaptureWith alphabet = do
    salt <- evalMaybe . saltFromBytes =<< forAll (Gen.bytes (Range.singleton 16))
    separator <- forAll (Gen.element (":;" :: String))
    -- A snapshot needs a variable for its inherited list, so the first entry never has a name of infector.
    first <- forAll ((,) <$> Gen.element (filter (not . isPrefixOf "INFECTOR_") (inheritedNamePool alphabet)) <*> genValue separator (inheritedSegment alphabet))
    rest <- forAll (Gen.list (Range.linear 0 5) ((,) <$> Gen.element (inheritedNamePool alphabet) <*> genValue separator (inheritedSegment alphabet)))
    let entries = first : rest
    changes <- forAll (Gen.list (Range.linear 1 4) (genChange separator alphabet))
    cabal <- evalEither (cabalEnvironment separator salt "/work/captures" (snapshotOf entries))
    let wrapper = foldl (flip (applyChange separator)) cabal changes
        inherited = Map.fromList (reverse [entry | entry@(name, _) <- entries, not ("INFECTOR_" `isPrefixOf` name)])
    let changed = [(before, after) | (name, before) <- Map.toList inherited, Just after <- [Map.lookup name wrapper], after /= before]
    cover 5 "a changed variable repeats an inherited segment" (any (repeats separator . fst) changed)
    cover 5 "a changed variable had the empty inherited value" (any (null . fst) changed)
    cover 5 "a changed variable keeps an empty inherited segment" (any (\(before, after) -> all (elem "" . plainSplit separator) [before, after]) changed)
    cover 5 "an inherited value becomes empty" (any (\(before, after) -> not (null before) && null after) changed)
    mapM_ (\(label, matches) -> cover 5 label (any matches changes)) changeLabels
    pure Capture{captureSalt = salt, captureSeparator = separator, captureEntries = entries, captureSnapshot = inherited, captureWrapper = wrapper}
  where
    repeats :: Char -> String -> Bool
    repeats separator value = let segments = plainSplit separator value in length segments /= Set.size (Set.fromList segments)

-- | The wrapper's observation of its environment, with the salt and the inherited list that it reads from that environment.
observe :: Capture -> Either String Observation
observe capture = do
    let wrapper = captureWrapper capture
    salt <- maybe (Left "the wrapper's environment lacks INFECTOR_CAPTURE_SALT") (either (Left . show) Right . parseSalt) (Map.lookup "INFECTOR_CAPTURE_SALT" wrapper)
    inherited <- maybe (Left "the wrapper's environment lacks INFECTOR_CAPTURE_INHERITED") (either (Left . show) Right . parseInherited) (Map.lookup "INFECTOR_CAPTURE_INHERITED" wrapper)
    either (Left . show) Right (observeEnvironment (captureSeparator capture) salt inherited (Map.toList wrapper))

-- | The parent's resolution of the wrapper's observation.
resolve :: Capture -> Either String Resolution
resolve capture = do
    observation <- observe capture
    either (Left . show) Right (resolveObservation (captureSeparator capture) (captureSalt capture) (snapshotOf (captureEntries capture)) (runIdOf (captureSalt capture)) observation)

withoutInfector :: Map String String -> Map String String
withoutInfector = Map.filterWithKey (\name _ -> not ("INFECTOR_" `isPrefixOf` name))

-- | One change that cabal could make, at a variable that the index picks among the current names that don't start with @INFECTOR_@.
type Change :: Type
data Change
    = AddVariable String String
    | ReplaceValue Int String
    | PrependSegments Int [String]
    | AppendSegments Int [String]
    | InsertSegments Int Int [String]
    | DropSegment Int Int
    | ReverseSegments Int
    | DuplicateSegment Int Int
    | RemoveVariable Int
    | EmptyValue Int
    | AddInfectorVariable String String
    deriving stock (Show)

genChange :: Char -> Alphabet -> Gen Change
genChange separator alphabet =
    Gen.choice
        [ AddVariable <$> Gen.element (newNamePool alphabet) <*> genValue separator (addedSegment alphabet)
        , ReplaceValue <$> index <*> genValue separator (addedSegment alphabet)
        , PrependSegments <$> index <*> segments
        , AppendSegments <$> index <*> segments
        , InsertSegments <$> index <*> index <*> segments
        , DropSegment <$> index <*> index
        , ReverseSegments <$> index
        , DuplicateSegment <$> index <*> index
        , RemoveVariable <$> index
        , EmptyValue <$> index
        , AddInfectorVariable <$> Gen.element ["INFECTOR_ACTIVE", "INFECTOR_OTHER"] <*> genValue separator (addedSegment alphabet)
        ]
  where
    index :: Gen Int
    index = Gen.int (Range.linear 0 7)

    segments :: Gen [String]
    segments = Gen.list (Range.linear 1 3) (addedSegment alphabet)

-- | The labels that the properties cover, one for each constructor of a change.
changeLabels :: [(LabelName, Change -> Bool)]
changeLabels =
    [ ("adds a variable", \case AddVariable{} -> True; _ -> False)
    , ("replaces a value", \case ReplaceValue{} -> True; _ -> False)
    , ("prepends segments", \case PrependSegments{} -> True; _ -> False)
    , ("appends segments", \case AppendSegments{} -> True; _ -> False)
    , ("inserts segments", \case InsertSegments{} -> True; _ -> False)
    , ("drops a segment", \case DropSegment{} -> True; _ -> False)
    , ("reorders segments", \case ReverseSegments{} -> True; _ -> False)
    , ("duplicates a segment", \case DuplicateSegment{} -> True; _ -> False)
    , ("removes a variable", \case RemoveVariable{} -> True; _ -> False)
    , ("empties a value", \case EmptyValue{} -> True; _ -> False)
    , ("adds a name of infector", \case AddInfectorVariable{} -> True; _ -> False)
    ]

-- | The environment after one change, with segments by the test's own splitting.
applyChange :: Char -> Change -> Map String String -> Map String String
applyChange separator change environment = case change of
    AddVariable name value -> Map.insert name value environment
    ReplaceValue target value -> atVariable target (const value)
    PrependSegments target added -> onSegments target (added <>)
    AppendSegments target added -> onSegments target (<> added)
    InsertSegments target position added -> onSegments target (\segments -> let (before, after) = splitAt (position `mod` (length segments + 1)) segments in before <> added <> after)
    DropSegment target position -> onSegments target (\segments -> let (before, after) = splitAt (position `mod` length segments) segments in before <> drop 1 after)
    ReverseSegments target -> onSegments target reverse
    DuplicateSegment target position -> onSegments target (\segments -> let (before, after) = splitAt (position `mod` length segments) segments in before <> take 1 after <> after)
    RemoveVariable target -> maybe environment (`Map.delete` environment) (pick target)
    EmptyValue target -> atVariable target (const "")
    AddInfectorVariable name value -> Map.insert name value environment
  where
    names :: [String]
    names = Map.keys (withoutInfector environment)

    pick :: Int -> Maybe String
    pick target = if null names then Nothing else Just (names !! (target `mod` length names))

    atVariable :: Int -> (String -> String) -> Map String String
    atVariable target edit = maybe environment (\name -> Map.adjust edit name environment) (pick target)

    onSegments :: Int -> ([String] -> [String]) -> Map String String
    onSegments target edit = atVariable target (intercalate [separator] . nonEmptyOr . edit . plainSplit separator)

    -- A value always has at least one segment, so a change that drops the last one leaves the empty segment.
    nonEmptyOr :: [String] -> [String]
    nonEmptyOr segments = if null segments then [""] else segments

inheritedNames :: [String]
inheritedNames = ["PATH", "HOME", "DATA_DIRS", "EMPTY", "LIBRARY_PATH", "INFECTOR_ACTIVE"]

newNames :: [String]
newNames = ["NEW_FIRST", "NEW_SECOND", "HOME"]

-- | A value of one to four segments at the separator, or the empty value.
genValue :: Char -> Gen String -> Gen String
genValue separator segment = Gen.frequency [(1, pure ""), (5, intercalate [separator] . toList <$> Gen.nonEmpty (Range.linear 1 4) segment)]

-- | A segment from a small pool, so values often repeat one, or the empty segment, or other text without a separator.
genSegment :: Gen String
genSegment =
    Gen.frequency
        [ (4, Gen.element ["/a", "/b", "/c", "/a/b"])
        , (1, pure "")
        , (1, Gen.string (Range.linear 1 4) (Gen.filter (`notElem` (":;" :: String)) Gen.unicode))
        ]

-- | The segments of a value at the separator, by the test's own splitting.
plainSplit :: Char -> String -> [String]
plainSplit separator value = case break (== separator) value of
    (segment, []) -> [segment]
    (segment, _ : rest) -> segment : plainSplit separator rest
