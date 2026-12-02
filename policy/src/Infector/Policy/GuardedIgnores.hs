{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The advisories that the project ignores, each on one package with a reason and the lint restrictions that keep the reason true.
The list is the one definition of an ignore: the advisory command reads it, and no configuration of the scanner holds another.
The HLint configuration @.hlint.yaml@ must hold every restriction that a listed ignore names, so an ignore can't outlive the rule behind its reason.
-}
module Infector.Policy.GuardedIgnores (
    GuardRule (..),
    GuardedIgnore (..),
    guardedAdvisories,
    lintConfigurationFindings,
    lintConfigurationDiagnostic,
    configurationBytesFindings,
    configurationBytesDiagnostic,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Foldable (toList)
import Data.Kind (Type)
import Data.List (sortOn)
import Data.List.NonEmpty (nonEmpty)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeLatin1)
import Data.Word (Word8)
import Infector.Policy.Gate (Diagnostic (Diagnostic))
import Numeric (showHex)

-- | A restriction of the HLint configuration that refuses a name everywhere, with an empty list of exceptions.
type GuardRule :: Type
data GuardRule
    = -- | A restricted function, by its name without a module, as HLint matches it.
      RestrictedFunction Text
    | -- | A restricted module, by its full name.
      RestrictedModule Text
    deriving stock (Eq, Ord, Show)

-- | An advisory that the project ignores on one package, with the reason and the restrictions that keep the reason true.
type GuardedIgnore :: Type
data GuardedIgnore = GuardedIgnore
    { guardedAdvisory :: Text
    , guardedPackage :: Text
    -- ^ The package whose findings of the advisory the ignore covers, and no other.
    , guardReason :: Text
    , guardRules :: [GuardRule]
    }
    deriving stock (Eq, Show)

{- | The closed list of the advisories that the project ignores.
The one listed advisory names two functions of base, which has no fixed release: @readFloat@ of the numeric module and @numberToRational@ of the lexer of @Read@.
In the source of the pinned base, @numberToRational@ has two callers.
@readFloatP@ in the internal numeric module, which doesn't export it, calls it with no bound on the exponent.
@numberToRangedRational@ in the lexer calls it only after its bound on the exponent, or for a number without an exponent.
The instances of @Read@ convert through @numberToInteger@ and @numberToRangedRational@, and the advisory names @read@ as its mitigation.
The restrictions thus name the two functions and the lexer's module, and no parser of @Read@.
A dependency that calls @readFloat@ itself stays outside them, unless an advisory names that dependency.
-}
guardedAdvisories :: [GuardedIgnore]
guardedAdvisories =
    [ GuardedIgnore
        "HSEC-2023-0007"
        "base"
        "base has no fixed release, and the lint gate refuses the functions that the advisory names"
        [RestrictedFunction "numberToRational", RestrictedFunction "readFloat", RestrictedModule "Text.Read.Lex"]
    ]

{- | The findings of the bytes of a configuration that HLint reads, one line each, from the bytes before any decoding.
Every byte must be a line feed or a printable ASCII byte, from the space to the tilde, so the file holds nothing else.
Any other byte is a finding that names its line, one more than the count of line feeds before it.
YAML also breaks a line at a carriage return, at U+0085, at U+2028, and at U+2029, and it keeps a non-breaking space inside a name.
Such a byte could thus hide a line from a decision that splits lines at line feeds alone, or make a restriction name something that never occurs.
-}
configurationBytesFindings :: ByteString -> [Text]
configurationBytesFindings bytes =
    [ "line " <> number lineNumber <> ": bytes outside printable ASCII and the line feed: " <> Text.unwords (map hexByte outside)
    | (lineNumber, segment) <- zip [1 :: Int ..] (ByteString.split lineFeed bytes)
    , let outside = filter (\byte -> byte < 0x20 || byte > 0x7E) (ByteString.unpack segment)
    , not (null outside)
    ]
  where
    hexByte :: Word8 -> Text
    hexByte byte = "0x" <> Text.justifyRight 2 '0' (Text.toUpper (Text.pack (showHex byte "")))

-- | The byte of a line feed, the one byte at which the decisions split a configuration into lines.
lineFeed :: Word8
lineFeed = 0x0A

-- | A number in decimal.
number :: Int -> Text
number = Text.pack . show

{- | The findings of an HLint configuration under a list of guarded ignores, one line each, or none for an accepted file.
The decision checks the bytes with 'configurationBytesFindings' first, and then reads the file line by line, split at line feeds.
A line matches one of the forms below character by character, with nothing stripped, or it's a finding with its number.

A blank line holds no byte, and a comment line holds @#@ in column 0.
An item reads exactly @- functions:@ or @- modules:@ in column 0, and its entries follow it.
An entry starts with @    - name: [a, b]@, an inline list with a comma and one space between the names and no padding.
It can instead start with @    - name:@ alone, with each name below it on a line @        - a@.
A name line stands directly below that line or below another name line, with comment and blank lines allowed between, and nowhere else.
A name line after an inline list or after a key is thus a finding, and so is a key line before the first entry of an item.
Every entry holds at least one name, so an inline list without a name, @    - name: []@, is a finding that names the entry's line.
Every item holds at least one entry.
An item line that no entry follows before the next item or the end of the file is a finding that names its line.
A function's name matches @[a-z_][A-Za-z0-9_']*@, and a module's name joins components that match @[A-Z][A-Za-z0-9_']*@ with dots.
The keys of an entry follow, each on a line of its own: @      within: []@ exactly once, and @      message: @ with its text at most once.
The text of a message starts with an ASCII letter or digit and holds no colon followed by a space and no space followed by @#@.
A message with either pair inside, or with a space at its end, is a finding.
A measurement found that HLint 3.10 can't read a message with a colon and a space inside, and that it reads and enforces the other two.
One space follows each dash and each colon of a form, and no line ends in a space, so a comment line that ends in one is a finding too.

Every entry must hold @within: []@, whatever names it holds, since HLint joins the exceptions of every entry for a name.
An entry without the key or without a name is a finding that names the line of its @- name:@.
A key with exceptions or a second key is a finding that names its own line.
Any other item, such as @- ignore:@, @- arguments:@, or @- warn:@, is outside the forms and so is a finding, without a look at its content.
An anchor, a reference to an anchor, a tag, a document marker, a flow map, a block scalar, and a message that continues on a further line are findings too.
Each restriction that a listed ignore names must stand in some entry, and a missing one is a finding that names the advisory and the name.
A name in a comment doesn't count.

A name that YAML reads as another type, such as @on@ or @null@, passes the decision.
A message that YAML can't read as text, such as one that ends in a colon, passes it as well.
HLint then can't read the file, and the lint gate fails, which the end-to-end suite pins.
The end-to-end suite also runs the real HLint with the repository's file over a probe for each guard, and each probe must give one restriction hint.

The decision doesn't check whether a restricted name can occur in a source as a variable.
The name @_@ passes it, HLint 3.10 reads the file, and the probe @probeValue = _@ gets no hint.
A measurement with HLint 3.10 found that it reads comment and blank lines alike at every position of the forms.
-}
lintConfigurationFindings :: [GuardedIgnore] -> ByteString -> [Text]
lintConfigurationFindings ignores bytes =
    configurationBytesFindings bytes
        <> [ "line " <> number lineNumber <> ": " <> finding
           | (lineNumber, finding) <- sortOn fst (reverse (readingFindings finished))
           ]
        <> [ guardedAdvisory ignore <> " on " <> guardedPackage ignore <> ": no entry restricts " <> ruleText rule
           | ignore <- ignores
           , rule <- guardRules ignore
           , restriction rule `notElem` readingNames finished
           ]
  where
    finished :: Reading
    finished = closeItem (foldl' readLine (Reading Nothing Nothing [] []) (zip [1 ..] (Text.lines (decodeLatin1 bytes))))

    restriction :: GuardRule -> (RestrictionKind, Text)
    restriction (RestrictedFunction name) = (Functions, name)
    restriction (RestrictedModule name) = (Modules, name)

    ruleText :: GuardRule -> Text
    ruleText (RestrictedFunction name) = "the function " <> name
    ruleText (RestrictedModule name) = "the module " <> name

-- | Whether an item restricts functions or modules.
type RestrictionKind :: Type
data RestrictionKind = Functions | Modules
    deriving stock (Eq)

-- | The form of one line of an HLint configuration, by the start of the line.
type LineForm :: Type
data LineForm
    = BlankLine
    | CommentLine
    | -- | An item of this kind, and whether the line reads exactly as the form.
      ItemLine RestrictionKind Bool
    | EntryLine EntryNames
    | -- | A line @        - @ with the text after it.
      NameLine Text
    | -- | The key @within@, and whether the line reads exactly @      within: []@.
      WithinLine Bool
    | -- | The key @message@, and whether its text is one of the form.
      MessageLine Bool
    | StrayLine

-- | The names on the line of an entry.
type EntryNames :: Type
data EntryNames
    = -- | Nothing follows @- name:@, so the names stand on the lines below.
      NamesBelow
    | -- | The texts between the commas of an inline list.
      InlineNames [Text]
    | -- | Text after @- name:@ that no inline list matches.
      MalformedNames

-- | The form of a line, which the start of the line decides.
lineForm :: Text -> LineForm
lineForm line
    | Text.null line = BlankLine
    | "#" `Text.isPrefixOf` line = CommentLine
    | Just rest <- Text.stripPrefix "- functions:" line = ItemLine Functions (Text.null rest)
    | Just rest <- Text.stripPrefix "- modules:" line = ItemLine Modules (Text.null rest)
    | Just rest <- Text.stripPrefix "    - name:" line = EntryLine (entryNames rest)
    | Just name <- Text.stripPrefix "        - " line = NameLine name
    | Just rest <- Text.stripPrefix "      within:" line = WithinLine (rest == " []")
    | Just rest <- Text.stripPrefix "      message:" line = MessageLine (maybe False messageText (Text.stripPrefix " " rest))
    | otherwise = StrayLine
  where
    entryNames :: Text -> EntryNames
    entryNames rest
        | Text.null rest = NamesBelow
        | Just inside <- Text.stripPrefix " [" rest >>= Text.stripSuffix "]" =
            InlineNames (if Text.null inside then [] else Text.splitOn ", " inside)
        | otherwise = MalformedNames

    messageText :: Text -> Bool
    messageText text = case Text.uncons text of
        Just (first, _) ->
            asciiAlphanumeric first
                && not (": " `Text.isInfixOf` text)
                && not (" #" `Text.isInfixOf` text)
                && not (" " `Text.isSuffixOf` text)
        Nothing -> False

-- | Whether a name has the shape of a restriction of this kind.
nameShape :: RestrictionKind -> Text -> Bool
nameShape Functions name = case Text.uncons name of
    Just (first, rest) -> (isAsciiLower first || first == '_') && Text.all identifierCharacter rest
    Nothing -> False
nameShape Modules name = all component (Text.splitOn "." name)
  where
    component :: Text -> Bool
    component text = case Text.uncons text of
        Just (first, rest) -> isAsciiUpper first && Text.all identifierCharacter rest
        Nothing -> False

-- | A character after the first of a name: an ASCII letter or digit, an underscore, or an apostrophe.
identifierCharacter :: Char -> Bool
identifierCharacter character = asciiAlphanumeric character || character == '_' || character == '\''

-- | An ASCII letter or digit.
asciiAlphanumeric :: Char -> Bool
asciiAlphanumeric character = isAsciiUpper character || isAsciiLower character || isDigit character

-- | The state of the reading of a configuration after some of its lines.
type Reading :: Type
data Reading = Reading
    { readingItem :: Maybe OpenItem
    , readingEntry :: Maybe OpenEntry
    , readingFindings :: [(Int, Text)]
    -- ^ The findings so far with their lines, in reverse order of discovery.
    , readingNames :: [(RestrictionKind, Text)]
    -- ^ The names that the entries restrict, each from a line of the forms.
    }

-- | The item that the last item line so far opened.
type OpenItem :: Type
data OpenItem = OpenItem
    { itemKind :: RestrictionKind
    , itemLine :: Int
    , itemAwaitsEntry :: Bool
    -- ^ Whether the item's line reads as the form and no entry has followed it yet.
    }

-- | The entry that the last entry line so far opened in the open item.
type OpenEntry :: Type
data OpenEntry = OpenEntry
    { entryLine :: Int
    , entryAwaitsName :: Bool
    , entryTakesNameLines :: Bool
    -- ^ Whether a name line may follow, since only name, comment, and blank lines came after @- name:@ alone.
    , entryHoldsWithin :: Bool
    , entryHoldsMessage :: Bool
    }

-- | The reading after one more numbered line.
readLine :: Reading -> (Int, Text) -> Reading
readLine reading (lineNumber, line) = case lineForm line of
    BlankLine -> reading
    CommentLine
        | " " `Text.isSuffixOf` line -> found "a comment that ends in a space" reading
        | otherwise -> reading
    ItemLine kind exact ->
        (if exact then id else found "an item that reads otherwise than exactly - functions: or - modules:")
            (closeItem reading){readingItem = Just (OpenItem kind lineNumber exact)}
    EntryLine names -> case readingItem reading of
        Nothing -> found "an entry outside an item" reading
        Just item -> openEntry item names (closeEntry reading){readingItem = Just item{itemAwaitsEntry = False}}
    NameLine name -> case (readingItem reading, readingEntry reading) of
        (Just item, Just entry)
            | entryTakesNameLines entry ->
                let named = reading{readingEntry = Just entry{entryAwaitsName = False}}
                 in if nameShape (itemKind item) name
                        then named{readingNames = (itemKind item, name) : readingNames reading}
                        else found (shapeFinding (itemKind item)) named
        _ -> found "a name line that stands neither below - name: alone nor below another name line" reading
    WithinLine exact -> key "within" exact entryHoldsWithin (\entry -> entry{entryHoldsWithin = True}) "a key within that reads otherwise than exactly within: []"
    MessageLine exact -> key "message" exact entryHoldsMessage (\entry -> entry{entryHoldsMessage = True}) "a message that doesn't start with an ASCII letter or digit, holds a colon and a space or a space and #, or ends in a space"
    StrayLine -> found "a line outside the forms of the configuration" (closeNameLines reading)
  where
    found :: Text -> Reading -> Reading
    found finding current = current{readingFindings = (lineNumber, finding) : readingFindings current}

    key :: Text -> Bool -> (OpenEntry -> Bool) -> (OpenEntry -> OpenEntry) -> Text -> Reading
    key name exact held hold inexact = case readingEntry reading of
        Nothing -> found ("a key " <> name <> " outside an entry") reading
        Just entry
            | held entry -> found ("a second key " <> name <> " in one entry") (closeNameLines reading)
            | otherwise -> (if exact then id else found inexact) reading{readingEntry = Just (hold entry){entryTakesNameLines = False}}

    openEntry :: OpenItem -> EntryNames -> Reading -> Reading
    openEntry item names current = case names of
        NamesBelow -> opened True True current
        InlineNames [] ->
            opened True False current
        InlineNames inline
            | all (nameShape (itemKind item)) inline -> (opened False False current){readingNames = map (itemKind item,) inline <> readingNames current}
            | otherwise -> found (shapeFinding (itemKind item)) (opened False False current)
        MalformedNames -> found "an entry whose names are neither on the lines below nor an inline list with a comma and one space between the names" (opened False False current)
      where
        opened :: Bool -> Bool -> Reading -> Reading
        opened awaitsName takesNameLines reached = reached{readingEntry = Just (OpenEntry lineNumber awaitsName takesNameLines False False)}

    shapeFinding :: RestrictionKind -> Text
    shapeFinding Functions = "a function's name that doesn't match [a-z_][A-Za-z0-9_']*"
    shapeFinding Modules = "a module's name whose components don't each match [A-Z][A-Za-z0-9_']*"

-- | The reading in which no name line may follow until the next entry.
closeNameLines :: Reading -> Reading
closeNameLines reading = reading{readingEntry = (\entry -> entry{entryTakesNameLines = False}) <$> readingEntry reading}

-- | The reading with the open entry closed, and a finding for a name or a key @within@ that it lacks.
closeEntry :: Reading -> Reading
closeEntry reading = case readingEntry reading of
    Nothing -> reading
    Just entry ->
        reading
            { readingEntry = Nothing
            , readingFindings =
                [(entryLine entry, "an entry without the key within: []") | not (entryHoldsWithin entry)]
                    <> [(entryLine entry, "an entry without a name") | entryAwaitsName entry]
                    <> readingFindings reading
            }

-- | The reading with the open item closed, and a finding for an item without an entry.
closeItem :: Reading -> Reading
closeItem reading = case readingItem closed of
    Just item | itemAwaitsEntry item -> closed{readingItem = Nothing, readingFindings = (itemLine item, "an item without an entry") : readingFindings closed}
    _ -> closed{readingItem = Nothing}
  where
    closed :: Reading
    closed = closeEntry reading

-- | The diagnostic of an HLint configuration that lacks a restriction of 'guardedAdvisories', or nothing for an accepted one.
lintConfigurationDiagnostic :: ByteString -> Maybe Diagnostic
lintConfigurationDiagnostic = findingsDiagnostic . lintConfigurationFindings guardedAdvisories

-- | The diagnostic of a configuration whose bytes 'configurationBytesFindings' refuses, or nothing for an accepted one.
configurationBytesDiagnostic :: ByteString -> Maybe Diagnostic
configurationBytesDiagnostic = findingsDiagnostic . configurationBytesFindings

-- | One diagnostic with a line for each finding, or nothing without a finding.
findingsDiagnostic :: [Text] -> Maybe Diagnostic
findingsDiagnostic findings = Diagnostic . Text.unlines . toList <$> nonEmpty findings
