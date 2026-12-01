{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The pure decision of the wrapper that cabal runs in place of each suite: what the wrapper writes to the capture directory.
The adapter reads the wrapper's environment, arguments, and working directory, and it writes exactly what the decision names.
The wrapper never runs the suite.
-}
module Infector.Core.CaptureWrapper (
    captureDirectoryOf,
    CaptureDecision (..),
    decideCapture,
    WrapperFailure (..),
    renderWrapperFailure,
    unsafeInLine,
    failureMarkerContent,
    captureName,
    unnamedFailureMarker,
) where

import Data.Bifunctor (first)
import Data.Bits (shiftR, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Char (
    GeneralCategory (Control, Format, LineSeparator, NotAssigned, ParagraphSeparator, PrivateUse, Surrogate),
    generalCategory,
    ord,
 )
import Data.Kind (Type)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Word (Word8)
import Infector.Core.CaptureFile (
    CaptureFile (CaptureFile, captureArguments, captureExecutable, captureObservation, captureRun, captureWorkingDirectory),
    encodeCaptureFile,
 )
import Infector.Core.CaptureProtocol (InheritedRejection (MalformedInheritedList), SaltRejection (MalformedSalt), parseInherited, parseSalt, runIdOf)
import Infector.Core.EnvironmentChange (
    ObservationFailure (InheritedListOfAnotherRun, InheritedListOfAnotherSeparator, NameNotUnicode, ValueNotUnicode),
    observeEnvironment,
    unicodeText,
 )
import Infector.Protocol.Digest (digestOf, renderDigest)

{- | The capture directory that selects the wrapper mode, given the environment's entries as the operating system lists them.
It's the value of the first entry named @INFECTOR_CAPTURE_DIR@ when that value is nonempty, and nothing otherwise.
A later entry never counts, so an empty first entry leaves the executable as the command-line tool.
-}
captureDirectoryOf :: [(String, String)] -> Maybe FilePath
captureDirectoryOf = protocolEntry "INFECTOR_CAPTURE_DIR"

-- | The value of the first entry with this name when it's nonempty, the rule of every protocol variable.
protocolEntry :: String -> [(String, String)] -> Maybe String
protocolEntry name entries = case lookup name entries of
    Just value | not (null value) -> Just value
    _ -> Nothing

-- | What the wrapper writes to the capture directory.
type CaptureDecision :: Type
data CaptureDecision
    = -- | The capture file with this name and these bytes.
      WriteCapture FilePath ByteString
    | {- | The failure marker with this name, whose content is 'failureMarkerContent' of this failure.
      The wrapper then writes no capture file, and it fails with this failure.
      -}
      WriteFailureMarker FilePath WrapperFailure
    deriving stock (Eq, Show)

{- | What the wrapper writes, given the separator, its environment as the operating system lists it, its arguments, and its working directory.

The first argument is the suite's executable, and the rest are the suite's arguments.
No argument fails with 'MissingSuiteExecutable', whose marker has the fixed name 'unnamedFailureMarker'.
The salt comes from @INFECTOR_CAPTURE_SALT@, and the inherited list comes from @INFECTOR_CAPTURE_INHERITED@.
For each of the two names, the first entry counts, and an empty value counts as absent.
An absent value fails with 'MissingSalt' or 'MissingInheritedList'.
A value that the strict parser refuses fails with 'RejectedSalt' or 'RejectedInheritedList'.
The observation of the environment comes next, and its failure fails the decision with 'ObservationFailed'.
An argument that isn't valid Unicode, the executable included, fails with 'ArgumentNotUnicode'.
A working directory that isn't valid Unicode fails with 'WorkingDirectoryNotUnicode'.
Valid Unicode means no lone surrogate, since the adapter decodes each byte that isn't UTF-8 as one.

On success, the capture holds the salt's run id, the executable, the arguments, the working directory, and the observation, in the encoding of 'encodeCaptureFile'.
Its name is 'captureName' of the executable followed by @.json@, and a failure's marker takes the same digits followed by @.failure@.
A failure writes nothing of the environment: no capture file exists, and the marker holds the failure's one line.
When more than one failure applies, the decision names one of them, and which one stays unspecified.
-}
decideCapture :: Char -> [(String, String)] -> [String] -> FilePath -> CaptureDecision
decideCapture separator entries arguments directory = case arguments of
    [] -> WriteFailureMarker unnamedFailureMarker MissingSuiteExecutable
    executable : suiteArguments -> either (WriteFailureMarker (digits <> ".failure")) (WriteCapture (digits <> ".json") . encodeCaptureFile) $ do
        salt <- protocolValue "INFECTOR_CAPTURE_SALT" MissingSalt (first RejectedSalt . parseSalt)
        inherited <- protocolValue "INFECTOR_CAPTURE_INHERITED" MissingInheritedList (first RejectedInheritedList . parseInherited)
        observation <- first ObservationFailed (observeEnvironment separator salt inherited entries)
        executableText <- argumentText executable
        suiteTexts <- traverse argumentText suiteArguments
        workingDirectory <- maybe (Left WorkingDirectoryNotUnicode) Right (unicodeText directory)
        Right
            CaptureFile
                { captureRun = runIdOf salt
                , captureExecutable = executableText
                , captureArguments = suiteTexts
                , captureWorkingDirectory = workingDirectory
                , captureObservation = observation
                }
      where
        digits :: String
        digits = captureName executable

        argumentText :: String -> Either WrapperFailure Text
        argumentText = maybe (Left ArgumentNotUnicode) Right . unicodeText
  where
    -- The first entry of a protocol variable, read by its parser, where an empty value counts as absent.
    protocolValue :: String -> WrapperFailure -> (String -> Either WrapperFailure a) -> Either WrapperFailure a
    protocolValue name missing parse = maybe (Left missing) parse (protocolEntry name entries)

{- | Why the wrapper writes no capture.
Its rendering is one line of a kebab-case code and at most a variable's name, and it never holds a value, an argument, or a path.
-}
type WrapperFailure :: Type
data WrapperFailure
    = -- | @INFECTOR_CAPTURE_SALT@ is absent or empty.
      MissingSalt
    | -- | The parser of salts refuses the value of @INFECTOR_CAPTURE_SALT@.
      RejectedSalt SaltRejection
    | -- | @INFECTOR_CAPTURE_INHERITED@ is absent or empty.
      MissingInheritedList
    | -- | The parser of inherited lists refuses the value of @INFECTOR_CAPTURE_INHERITED@.
      RejectedInheritedList InheritedRejection
    | -- | The wrapper got no argument, so it has no suite executable.
      MissingSuiteExecutable
    | -- | An argument isn't valid Unicode, the executable included.
      ArgumentNotUnicode
    | -- | The working directory isn't valid Unicode.
      WorkingDirectoryNotUnicode
    | -- | The observation of the environment failed.
      ObservationFailed ObservationFailure
    | {- | The capture directory refused the capture file or the marker.
      Only the adapter meets this failure, so 'decideCapture' never returns it.
      -}
      UnwritableCaptureDirectory
    | {- | A failure that no rule of the decision names, such as a working directory that the operating system can't give.
      Only the adapter meets this failure, so 'decideCapture' never returns it, and the adapter writes no file for it.
      -}
      UnexpectedFailure
    deriving stock (Eq, Show)

{- | The failure's one line: a kebab-case code, and for a value failure a space and the variable's name.
The line holds the name only when no character of the name is in Unicode's general categories Cc, Cf, Zl, Zp, Cs, Co, or Cn.
Otherwise the line is the code alone.
A control character, a line or paragraph separator, or a bidirectional control in a name thus never breaks or reorders the line.
The codes are @missing-salt@, @malformed-salt@, @missing-inherited-list@, @malformed-inherited-list@, @missing-suite-executable@, @argument-not-unicode@, and @working-directory-not-unicode@.
The observation's failures give @name-not-unicode@, @value-not-unicode@, @inherited-list-of-another-run@, and @inherited-list-of-another-separator@.
The adapter's own failures give @unwritable-capture-directory@ and @unexpected-failure@.
-}
renderWrapperFailure :: WrapperFailure -> Text
renderWrapperFailure failure = case failure of
    MissingSalt -> "missing-salt"
    RejectedSalt MalformedSalt -> "malformed-salt"
    MissingInheritedList -> "missing-inherited-list"
    RejectedInheritedList MalformedInheritedList -> "malformed-inherited-list"
    MissingSuiteExecutable -> "missing-suite-executable"
    ArgumentNotUnicode -> "argument-not-unicode"
    WorkingDirectoryNotUnicode -> "working-directory-not-unicode"
    ObservationFailed NameNotUnicode -> "name-not-unicode"
    ObservationFailed (ValueNotUnicode name)
        | Text.any unsafeInLine name -> "value-not-unicode"
        | otherwise -> "value-not-unicode " <> name
    ObservationFailed InheritedListOfAnotherRun -> "inherited-list-of-another-run"
    ObservationFailed InheritedListOfAnotherSeparator -> "inherited-list-of-another-separator"
    UnwritableCaptureDirectory -> "unwritable-capture-directory"
    UnexpectedFailure -> "unexpected-failure"

{- | Whether a character keeps a name or an argument out of a one-line message: its general category is Cc, Cf, Zl, Zp, Cs, Co, or Cn.
Such a character could break the line, reorder it, or show as nothing.
-}
unsafeInLine :: Char -> Bool
unsafeInLine character = generalCategory character `elem` [Control, Format, LineSeparator, ParagraphSeparator, Surrogate, PrivateUse, NotAssigned]

-- | The content of a failure marker: the failure's line and one line feed, in UTF-8.
failureMarkerContent :: WrapperFailure -> ByteString
failureMarkerContent failure = encodeUtf8 (renderWrapperFailure failure <> "\n")

{- | The 16 lowercase hexadecimal digits that name a suite's capture file and its failure marker.
They render the protocol's 64-bit digest of the executable argument's code points in UTF-8.
A lone surrogate there takes the three bytes that UTF-8's pattern gives its code point.
An executable argument that isn't valid Unicode thus has digits too.
-}
captureName :: String -> String
captureName executable = Text.unpack (renderDigest (digestOf (ByteString.pack (concatMap codePointBytes executable))))
  where
    -- The bytes of UTF-8's pattern for a code point, which a lone surrogate gets as well, since it lies below U+10000.
    codePointBytes :: Char -> [Word8]
    codePointBytes character
        | point < 0x80 = [fromIntegral point]
        | point < 0x800 = [0xC0 .|. high 6, continuation 0]
        | point < 0x10000 = [0xE0 .|. high 12, continuation 6, continuation 0]
        | otherwise = [0xF0 .|. high 18, continuation 12, continuation 6, continuation 0]
      where
        point :: Int
        point = ord character

        high :: Int -> Word8
        high shift = fromIntegral (point `shiftR` shift)

        continuation :: Int -> Word8
        continuation shift = 0x80 .|. fromIntegral ((point `shiftR` shift) .&. 0x3F)

-- | The name of the failure marker of a wrapper without an argument, which no name of 16 hexadecimal digits can equal.
unnamedFailureMarker :: FilePath
unnamedFailureMarker = "missing-suite-executable.failure"
