{-# LANGUAGE OverloadedStrings #-}

{- | The text that a source span covers, and the text with a replacement at a span.
The cases compare them with positions that GHC 9.14.1 reported and with a model of GHC's position rule.
Each case first checks its expectations with the model of the source positions and then checks the code under test.
-}
module SourceTextTests (sourceTextTests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Kind (Type)
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Hedgehog (Gen, Property, PropertyT, cover, evalEither, evalMaybe, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Infector.Protocol.MutantIdentity (SourceSpan, sourceSpan)
import Infector.Protocol.SourceText (PatchRefusal (OriginalDiffers, SpanOutsideSource), characterAfter, patchLine, patchSpan, sourceText, spanOffsets, spanText, spanUtf16Columns)
import SourcePositionModel (Position, modelSpanText, modelText, positionAfter, positions)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

sourceTextTests :: TestTree
sourceTextTests = testGroup "source text" [testGroup "spanText" [measuredTests, edgeTests, modelProperties], patchTests, utf16ColumnTest, offsetTests, followingCharacterTest, patchLineTest]

utf16ColumnTest :: TestTree
utf16ColumnTest =
    testCase "viewer columns count UTF-16 code units independently on both lines" $ do
        source <- maybe (assertFailure "invalid UTF-8") pure (sourceText (encodeUtf8 "😀\tx\n\t😀y\r\n"))
        sites <- traverse spanFrom [(1, 9, 2, 11), (1, 1, 1, 2), (1, 3, 2, 1), (2, 12, 3, 1)]
        map (spanUtf16Columns source) sites @?= [Just (4, 5), Just (1, 3), Nothing, Just (6, 1)]

followingCharacterTest :: TestTree
followingCharacterTest =
    testCase "characterAfter distinguishes CRLF from a carriage return inside a line or at EOF" $ do
        source <- maybe (assertFailure "invalid UTF-8") pure (sourceText "x\r\nx\ry\nx\nx\r")
        sites <- traverse spanFrom [(1, 1, 1, 2), (2, 1, 2, 2), (3, 1, 3, 2), (4, 1, 4, 2), (4, 1, 4, 3), (5, 1, 5, 1)]
        map (characterAfter source) sites @?= [Nothing, Just '\r', Nothing, Just '\r', Nothing, Nothing]

patchLineTest :: TestTree
patchLineTest =
    testCase "patchLine requires a matching original and a span on one source line" $ do
        source <- maybe (assertFailure "invalid UTF-8") pure (sourceText (encodeUtf8 "\té+界\r\nz"))
        operator <- spanFrom (1, 10, 1, 11)
        crossing <- spanFrom (1, 10, 2, 2)
        insideTab <- spanFrom (1, 3, 1, 9)
        patchLine source operator "+" "-" @?= Just ("\té+界\r", "\té-界\r")
        patchLine source operator "*" "-" @?= Nothing
        patchLine source crossing "+界\r\nz" "-" @?= Nothing
        patchLine source insideTab "" "-" @?= Nothing

{- | The offsets of a span's start and end in code points.
The measured examples hold files of the first experiment of the third unit, each with spans that GHC 9.14.1 reported for occurrences of @+@.
Each span comes with the start and the end of the occurrence's span in the buffer that GHC lexed.
That buffer equals the file's text without its byte order mark.
-}
offsetTests :: TestTree
offsetTests =
    testGroup
        "spanOffsets"
        [ offsetsOf
            "counts a tab as one code point, wherever its expansion ends"
            measuredTabs
            [((4, 17, 4, 18), Just (54, 55)), ((7, 25, 7, 26), Just (94, 95)), ((10, 28, 10, 29), Just (138, 139)), ((13, 12, 13, 13), Just (178, 179)), ((13, 19, 13, 20), Just (182, 183))]
        , offsetsOf "doesn't count a byte order mark" measuredMark [((4, 9, 4, 10), Just (42, 43))]
        , offsetsOf
            "counts each code point beyond ASCII as one, on the operator's line and on earlier lines"
            measuredWide
            [((8, 10, 8, 11), Just (129, 130)), ((11, 10, 11, 11), Just (160, 161)), ((14, 20, 14, 21), Just (201, 202)), ((17, 22, 17, 23), Just (244, 245))]
        , offsetsOf "gives the physical place of a span on which a line pragma moves another occurrence" measuredLineSelf [((4, 11, 4, 12), Just (59, 60))]
        , offsetsOf
            "gives offsets across lines and at the end of the file, and nothing where spanText gives nothing"
            threeLines
            [((1, 1, 1, 3), Just (0, 2)), ((2, 1, 3, 1), Just (6, 13)), ((4, 1, 4, 1), Just (19, 19)), ((5, 1, 5, 1), Nothing)]
        , offsetsOf "gives nothing for a column inside a tab's expansion" (encodeUtf8 "a\tb\n") [((1, 9, 1, 10), Just (2, 3)), ((1, 3, 1, 9), Nothing)]
        , testProperty "gives the numbers of code points before a text placed between two others and before its end" placedTextOffsets
        , testProperty "gives offsets exactly where spanText gives a text, and that text lies between them" offsetsAgreeWithSpanText
        ]

-- | Expects each span of the file's bytes to have these offsets, or none.
offsetsOf :: String -> ByteString -> [(Bounds, Maybe (Int, Int))] -> TestTree
offsetsOf description bytes expectations =
    testCase description $ do
        text <- maybe (assertFailure "sourceText refuses UTF-8 bytes") pure (sourceText bytes)
        spans <- traverse (spanFrom . fst) expectations
        map (spanOffsets text) spans @?= map snd expectations

{- | A text placed between two others starts after the code points of the text before it and ends after its own.
The file may start with a byte order mark, which no offset counts.
-}
placedTextOffsets :: Property
placedTextOffsets = property $ do
    before <- forAll genFileText
    placed <- forAll genFileText
    after <- forAll genFileText
    marked <- forAll Gen.bool
    site <- spanBetween before placed
    text <- evalMaybe (sourceText ((if marked then ByteString.pack [0xEF, 0xBB, 0xBF] else "") <> encodeUtf8 (before <> placed <> after)))
    spanOffsets text site === Just (Text.length before, Text.length (before <> placed))

-- | For any span of a generated file, the offsets exist exactly when 'spanText' gives a text, which then lies between them in the file's text.
offsetsAgreeWithSpanText :: Property
offsetsAgreeWithSpanText = property $ do
    whole <- forAll genFileText
    first <- forAll (genPosition whole)
    second <- forAll (genPosition whole)
    let (startLine, startColumn) = min first second
        (endLine, endColumn) = max first second
    site <- evalEither (sourceSpan startLine startColumn endLine endColumn)
    text <- evalMaybe (sourceText (encodeUtf8 whole))
    let covered = spanText text site
    cover 10 "the span covers a text" (isJust covered)
    cover 10 "the span covers no text" (isNothing covered)
    fmap (\(start, end) -> Text.take (end - start) (Text.drop start whole)) (spanOffsets text site) === covered

-- | The file with tabs of the first experiment of the third unit.
measuredTabs :: ByteString
measuredTabs =
    encodeUtf8
        "module Tabs where\n\nt1 :: Int -> Int -> Int\nt1 a b = a\t+ b\n\nt3 :: Int -> Int -> Int\nt3 a b =\ta\t+\tb\n\nt5 :: Int -> Int -> Int\nt5 a b = (\t\ta) + b\n\nt6 :: Int -> Int -> Int\nt6 a b = a +\tb + a\n"

-- | The file with a byte order mark of that experiment.
measuredMark :: ByteString
measuredMark = ByteString.pack [0xEF, 0xBB, 0xBF] <> encodeUtf8 "module Bom where\n\nf :: Int -> Int\nf a = a + 1\n"

-- | The file with characters beyond ASCII of that experiment, on the operators' lines and on an earlier line.
measuredWide :: ByteString
measuredWide =
    encodeUtf8
        "module NonAscii where\n\n-- Gr\246\223e, \26085\26412\35486, \128512 in a comment on an earlier line\nlabel :: String\nlabel = \"\233\119909\128512\"\n\nm1 :: Int -> Int\nm1 \233 = \233 + 1\n\nm3 :: Int -> Int\nm3 \119909 = \119909 + 1\n\nm4 :: Int -> Int\nm4 a = length \"\128512\128512\" + a\n\nm5 :: Int -> Int\nm5 a = length \"e\769\26085\26412\" + a\n"

-- | The file of that experiment whose line pragma names the file itself and puts a later @+@ on the reported position of an earlier one.
measuredLineSelf :: ByteString
measuredLineSelf =
    encodeUtf8
        "module LineSelf where\n\nf, g :: Int -> Int -> Int\nf a b = a + b\n{-# LINE 4 \"LineSelf.hs\" #-}\ng a b = a + b\n\nh :: Int -> Int\nh a = a + 100\n{-# LINE 200 \"LineSelf.hs\" #-}\nk :: Int -> Int\nk a = a + 200\n"

{- | The files of experiment 8, byte for byte, with spans whose positions GHC 9.14.1 reported for them.
The experiment's findings give the start column of each @+@.
Every other span comes from @-ddump-parsed-ast@ of GHC 9.14.1 over the same files, whose inclusive end columns each span here turns into exclusive ones.
-}
measuredTests :: TestTree
measuredTests =
    testGroup
        "positions that GHC reported"
        [ spansOf
            "finds the text after tabs at several columns"
            tabs
            [ ((4, 17, 4, 18), Just "+")
            , ((4, 10, 4, 20), Just "a\t+ b")
            , ((6, 25, 6, 26), Just "+")
            , ((8, 25, 8, 26), Just "+")
            , ((10, 1, 11, 14), Just "t4 a b =\n\ta + b")
            , ((11, 11, 11, 12), Just "+")
            , ((11, 9, 11, 14), Just "a + b")
            , ((13, 28, 13, 29), Just "+")
            , ((13, 10, 13, 27), Just "(\t\ta)")
            , ((15, 12, 15, 13), Just "+")
            , ((15, 19, 15, 20), Just "+")
            , ((17, 17, 17, 18), Just "+")
            ]
        , spansOf
            "counts each code point inside and outside the Basic Multilingual Plane as one column"
            multibyte
            [ ((4, 10, 4, 11), Just "+")
            , ((4, 4, 4, 5), Just "é")
            , ((4, 8, 4, 13), Just "é + 1")
            , ((6, 10, 6, 11), Just "+")
            , ((6, 4, 6, 5), Just "あ")
            , ((8, 10, 8, 11), Just "+")
            , ((8, 4, 8, 5), Just "𝑥")
            , ((10, 20, 10, 21), Just "+")
            , ((10, 15, 10, 19), Just "\x22😀😀\x22")
            , ((10, 8, 10, 23), Just "length \x22😀😀\x22 + a")
            , ((12, 19, 12, 20), Just "+")
            , ((12, 17, 12, 22), Just "a + 1")
            ]
        , spansOf
            "counts the carriage return before each line feed of a file as a column of its line"
            crlf
            [ ((4, 10, 4, 11), Just "+")
            , ((4, 1, 4, 13), Just "c1 a = a + 1")
            , ((6, 12, 6, 13), Just "+")
            , ((6, 16, 6, 17), Just "+")
            , ((6, 1, 6, 19), Just "c2 a b = a + b + 1")
            , ((7, 1, 7, 1), Just "")
            ]
        , spansOf
            "doesn't count a byte order mark at the start of the file"
            byteOrderMark
            [ ((1, 59, 1, 60), Just "+")
            , ((1, 1, 1, 7), Just "module")
            , ((1, 57, 1, 62), Just "a + 1")
            , ((2, 28, 2, 29), Just "+")
            , ((3, 1, 3, 1), Just "")
            ]
        , spansOf "counts a form feed as one column" (controlCharacter "T07aFormFeed" "\f") (controlExpectations "\f")
        , spansOf "counts a vertical tab as one column" (controlCharacter "T07bVerticalTab" "\v") (controlExpectations "\v")
        , spansOf "counts a lone carriage return as one column of its line" (controlCharacter "T07cLoneCr" "\r") (controlExpectations "\r")
        ]

{- | Spans at the edges of lines and of the file, and positions that don't exist.
Each case that expects nothing for a span also expects a text for a span of the same file.
-}
edgeTests :: TestTree
edgeTests =
    testGroup
        "edges"
        [ spansOf "covers several lines with the line feeds between them" threeLines [((1, 3, 3, 3), Just "rst\nsecond\nth")]
        , spansOf "ends a span at the end of its line" threeLines [((2, 1, 2, 7), Just "second"), ((2, 4, 3, 1), Just "ond\n")]
        , spansOf
            "gives the empty text for an empty span, also at the end of a line and at the end of the file"
            threeLines
            [((2, 3, 2, 3), Just ""), ((2, 7, 2, 7), Just ""), ((4, 1, 4, 1), Just "")]
        , spansOf
            "gives nothing for a line beyond the file, whose last line after the final line feed holds only the end"
            threeLines
            [((4, 1, 4, 1), Just ""), ((5, 1, 5, 1), Nothing), ((3, 1, 5, 1), Nothing), ((4, 1, 4, 2), Nothing)]
        , spansOf
            "gives no line after the last one of a file that doesn't end with a line feed"
            (encodeUtf8 "first\nsecond")
            [((2, 1, 2, 7), Just "second"), ((3, 1, 3, 1), Nothing)]
        , spansOf
            "gives nothing for a column beyond the end of its line, where a carriage return counts"
            (encodeUtf8 "ab\r\ncd\n")
            [((1, 1, 1, 4), Just "ab\r"), ((1, 1, 1, 5), Nothing), ((1, 5, 2, 1), Nothing), ((2, 1, 2, 3), Just "cd")]
        , spansOf
            "gives nothing for a column inside a tab's expansion"
            (encodeUtf8 "a\tb\n")
            [((1, 2, 1, 9), Just "\t"), ((1, 3, 1, 9), Nothing), ((1, 1, 1, 8), Nothing), ((1, 9, 1, 10), Just "b")]
        , undecodableTest
        ]

-- | Three lines, each ended by a line feed, so the end of the file lies at line 4 and column 1.
threeLines :: ByteString
threeLines = encodeUtf8 "first\nsecond\nthird\n"

{- | The text @aéb@ in UTF-8 and five byte strings that aren't UTF-8.
These are @é@ in Latin-1, a lone continuation byte, a sequence that the input cuts short, an overlong encoding of @)@, and an encoded surrogate.
-}
undecodableTest :: TestTree
undecodableTest =
    testCase "refuses bytes that aren't UTF-8 and accepts the same text in UTF-8" $ do
        map modelText inputs @?= expected
        whole <- spanFrom (1, 1, 1, 4)
        [(`spanText` whole) <$> sourceText bytes | bytes <- inputs] @?= map (fmap Just) expected
  where
    inputs :: [ByteString]
    inputs =
        encodeUtf8 "aéb"
            : map ByteString.pack [[0x61, 0xE9, 0x62], [0x61, 0x80, 0x62], [0x61, 0xC3], [0x61, 0xC0, 0xA9, 0x62], [0x61, 0xED, 0xA0, 0x80, 0x62]]

    expected :: [Maybe Text]
    expected = Just "aéb" : replicate 5 Nothing

-- | Properties that compare 'spanText' with the model on generated files.
modelProperties :: TestTree
modelProperties =
    testGroup
        "model"
        [ testProperty "gives back a text placed between two texts at the span that the model computes for it" placedTextComesBack
        , testProperty "gives what the model gives for spans in and around a generated file, also where a position doesn't exist" agreesWithModel
        ]

{- | A text between two others comes back at the span from the position after the text before it to the position after itself.
The file may start with a byte order mark, and any of the three texts may hold line feeds or be empty.
-}
placedTextComesBack :: Property
placedTextComesBack = property $ do
    before <- forAll genFileText
    placed <- forAll genFileText
    after <- forAll genFileText
    marked <- forAll Gen.bool
    let start@(startLine, startColumn) = positionAfter before
        end@(endLine, endColumn) = positionAfter (before <> placed)
        bytes = (if marked then ByteString.pack [0xEF, 0xBB, 0xBF] else "") <> encodeUtf8 (before <> placed <> after)
    modelSpanText (before <> placed <> after) start end === Just placed
    site <- evalEither (sourceSpan startLine startColumn endLine endColumn)
    fmap (`spanText` site) (sourceText bytes) === Just (Just placed)

{- | Each position of a span belongs to a code point or the end of the file, or it's any line and column up to one beyond the file.
The second kind often lands inside a tab's expansion, beyond the end of a line, or beyond the file.
-}
agreesWithModel :: Property
agreesWithModel = property $ do
    text <- forAll genFileText
    first <- forAll (genPosition text)
    second <- forAll (genPosition text)
    let (startLine, startColumn) = min first second
        (endLine, endColumn) = max first second
        modelled = modelSpanText text (startLine, startColumn) (endLine, endColumn)
    cover 10 "both positions exist" (isJust modelled)
    cover 10 "a position doesn't exist" (isNothing modelled)
    site <- evalEither (sourceSpan startLine startColumn endLine endColumn)
    fmap (`spanText` site) (sourceText (encodeUtf8 text)) === Just modelled

{- | Text biased toward the characters whose columns GHC counts with care: tabs, line feeds, carriage returns, form feeds, vertical tabs, and characters outside ASCII and the Basic Multilingual Plane.
It never holds a byte order mark.
-}
genFileText :: Gen Text
genFileText = Gen.text (Range.linear 0 32) character
  where
    character :: Gen Char
    character =
        Gen.frequency
            [ (10, Gen.alphaNum)
            , (3, Gen.element [' ', '+', '(', ')'])
            , (3, pure '\t')
            , (2, pure '\n')
            , (1, Gen.element ['\r', '\f', '\v'])
            , (2, Gen.element ['é', 'あ', '✓', '𝑥', '𝄞', '😀'])
            ]

genPosition :: Text -> Gen (Int, Int)
genPosition text =
    Gen.choice
        [ Gen.element existing
        , (,) <$> Gen.int (Range.constant 1 (maximum (map fst existing) + 1)) <*> Gen.int (Range.constant 1 (maximum (map snd existing) + 1))
        ]
  where
    existing :: [(Int, Int)]
    existing = positions text

tabs :: ByteString
tabs =
    lineFeedLines
        [ "module T01Tabs (t1, t2, t3, t4, t5, t6, t7) where"
        , ""
        , "t1 :: Int -> Int -> Int"
        , "t1 a b = a\t+ b"
        , "t2 :: Int -> Int -> Int"
        , "t2 a b = a      \t+ b"
        , "t3 :: Int -> Int -> Int"
        , "t3 a b =\ta\t+\tb"
        , "t4 :: Int -> Int -> Int"
        , "t4 a b ="
        , "\ta + b"
        , "t5 :: Int -> Int -> Int"
        , "t5 a b = (\t\ta) + b"
        , "t6 :: Int -> Int -> Int"
        , "t6 a b = a +\tb + a"
        , "t7 :: Int -> Int -> Int"
        , "t7 a b = ab\t+ b where ab = a"
        ]

multibyte :: ByteString
multibyte =
    lineFeedLines
        [ "module T02Multibyte (m1, m2, m3, m4, m5) where"
        , ""
        , "m1 :: Int -> Int"
        , "m1 é = é + 1"
        , "m2 :: Int -> Int"
        , "m2 あ = あ + 1"
        , "m3 :: Int -> Int"
        , "m3 𝑥 = 𝑥 + 1"
        , "m4 :: Int -> Int"
        , "m4 a = length \x22😀😀\x22 + a"
        , "m5 :: Int -> Int"
        , "m5 a = {- ✓𝄞 -} a + 1"
        ]

crlf :: ByteString
crlf =
    encodeUtf8 . Text.concat . map (<> "\r\n") $
        [ "module T03Crlf (c1, c2) where"
        , ""
        , "c1 :: Int -> Int"
        , "c1 a = a + 1"
        , "c2 :: Int -> Int -> Int"
        , "c2 a b = a + b + 1"
        ]

byteOrderMark :: ByteString
byteOrderMark =
    ByteString.pack [0xEF, 0xBB, 0xBF]
        <> lineFeedLines
            [ "module T04Bom (o1, o2) where { o1 :: Int -> Int; o1 a = a + 1;"
            , "o2 :: Int -> Int; o2 a = a + 2 }"
            ]

-- | A file of experiment 8 with this module name and this control character between the @a@ and the @+@ of line 4.
controlCharacter :: Text -> Text -> ByteString
controlCharacter name control =
    lineFeedLines
        [ "module " <> name <> " (g1, g2) where"
        , ""
        , "g1 :: Int -> Int -> Int"
        , "g1 a b = a" <> control <> "+ b"
        , "g2 :: Int -> Int"
        , "g2 a = a + 2"
        ]

controlExpectations :: Text -> [(Bounds, Maybe Text)]
controlExpectations control =
    [ ((4, 12, 4, 13), Just "+")
    , ((4, 10, 4, 15), Just ("a" <> control <> "+ b"))
    , ((6, 10, 6, 11), Just "+")
    ]

-- | The UTF-8 bytes of the lines, each ended by a line feed.
lineFeedLines :: [Text] -> ByteString
lineFeedLines = encodeUtf8 . Text.unlines

-- | The start line, the start column, the end line, and the end column of a span, whose end column lies one past its last character.
type Bounds :: Type
type Bounds = (Int, Int, Int, Int)

{- | Expects that each span of the file's bytes covers the given text, or that a position of the span doesn't exist.
The case checks its expectations with the model before it checks 'spanText'.
-}
spansOf :: String -> ByteString -> [(Bounds, Maybe Text)] -> TestTree
spansOf description bytes expectations =
    testCase description $ do
        modelled <- maybe (assertFailure "the model reads the bytes as no UTF-8 text") pure (modelText bytes)
        [modelSpanText modelled (startLine, startColumn) (endLine, endColumn) | ((startLine, startColumn, endLine, endColumn), _) <- expectations]
            @?= map snd expectations
        text <- maybe (assertFailure "sourceText refuses UTF-8 bytes") pure (sourceText bytes)
        spans <- traverse (spanFrom . fst) expectations
        map (spanText text) spans @?= map snd expectations

{- | The replacement of the text at a span, with examples whose expectations the model checks first, and properties over generated files.
Each case that expects a refusal also expects the function to accept a span of the same source.
-}
patchTests :: TestTree
patchTests =
    testGroup
        "patchSpan"
        [ patchesOf
            "replaces a span over several lines and keeps the text before and after it"
            threeLines
            [((1, 3, 3, 3), "rst\nsecond\nth", "X", Right "fiXird\n")]
        , patchesOf
            "counts a tab and a character beyond ASCII before the span as spanText does, and refuses a column inside the tab"
            (encodeUtf8 "\té + 𝑥\n")
            [((1, 11, 1, 12), "+", "*", Right "\té * 𝑥\n"), ((1, 3, 1, 9), "", "*", Left SpanOutsideSource)]
        , patchesOf
            "takes a replacement shorter or longer than the original"
            threeLines
            [ ((2, 1, 2, 7), "second", "2nd", Right "first\n2nd\nthird\n")
            , ((2, 1, 2, 7), "second", "the second line", Right "first\nthe second line\nthird\n")
            ]
        , patchesOf
            "inserts the replacement at an empty span whose stated original is empty"
            threeLines
            [((2, 4, 2, 4), "", "-", Right "first\nsec-ond\nthird\n"), ((4, 1, 4, 1), "", "fourth", Right "first\nsecond\nthird\nfourth")]
        , patchesOf
            "refuses a span that covers no text of the source"
            threeLines
            [((5, 1, 5, 1), "", "x", Left SpanOutsideSource), ((4, 1, 4, 2), "", "x", Left SpanOutsideSource), ((1, 1, 1, 6), "first", "x", Right "x\nsecond\nthird\n")]
        , patchesOf
            "refuses a span whose text isn't the stated original, and names the text that the span covers"
            threeLines
            [((1, 1, 1, 6), "frist", "1st", Left (OriginalDiffers "first")), ((1, 1, 1, 6), "first", "1st", Right "1st\nsecond\nthird\n")]
        , patchesOf
            "gives a result without the byte order mark that the source's bytes began with"
            (ByteString.pack [0xEF, 0xBB, 0xBF] <> encodeUtf8 "ab\n")
            [((1, 1, 1, 2), "a", "x", Right "xb\n")]
        , testProperty "keeps the text before and after the span, and the replacement comes back at its own span" replacedTextComesBack
        , testProperty "gives the source's text again when the replacement gives way to the original" patchingBackRestores
        , testProperty "refuses a stated original that differs from the text at the span, naming that text" refusesAnotherOriginal
        ]

{- | Expects each replacement at a span of the file's bytes to give the result or the refusal.
The case first checks each expectation with the model.
There the span covers the stated original, the named text, or no text, and an accepted result is the model's text with the replacement at the span.
-}
patchesOf :: String -> ByteString -> [(Bounds, Text, Text, Either PatchRefusal Text)] -> TestTree
patchesOf description bytes expectations =
    testCase description $ do
        modelled <- maybe (assertFailure "the model reads the bytes as no UTF-8 text") pure (modelText bytes)
        [modelPatch modelled (startLine, startColumn) (endLine, endColumn) original replacement | ((startLine, startColumn, endLine, endColumn), original, replacement, _) <- expectations]
            @?= [expected | (_, _, _, expected) <- expectations]
        text <- maybe (assertFailure "sourceText refuses UTF-8 bytes") pure (sourceText bytes)
        spans <- traverse (\(bounds, _, _, _) -> spanFrom bounds) expectations
        [patchSpan text site original replacement | (site, (_, original, replacement, _)) <- zip spans expectations]
            @?= [expected | (_, _, _, expected) <- expectations]

{- | The model's text with the replacement in place of the stated original at the span, or the refusal that the model gives.
The text before the start position and the text from the end position on stay unchanged.
-}
modelPatch :: Text -> Position -> Position -> Text -> Text -> Either PatchRefusal Text
modelPatch text start end original replacement = case modelSpanText text start end of
    Nothing -> Left SpanOutsideSource
    Just covered
        | covered /= original -> Left (OriginalDiffers covered)
        | otherwise -> Right (kept (< start) <> replacement <> kept (>= end))
  where
    kept :: (Position -> Bool) -> Text
    kept wanted = Text.pack [character | (position, character) <- zip (positions text) (Text.unpack text), wanted position]

{- | A text between two others gives way to a replacement at the span that the model computes for it.
The two others stay unchanged, and the replacement comes back at the span from the old start to the position after the replacement.
The file may start with a byte order mark, and any of the texts may hold line feeds or be empty.
-}
replacedTextComesBack :: Property
replacedTextComesBack = property $ do
    (before, placed, after, replacement) <- forAll ((,,,) <$> genFileText <*> genFileText <*> genFileText <*> genFileText)
    marked <- forAll Gen.bool
    cover 10 "the span covers several lines" ('\n' `Text.elem` placed)
    cover 10 "a tab stands before the span" ('\t' `Text.elem` before)
    cover 10 "the replacement's length differs from the original's" (Text.length replacement /= Text.length placed)
    text <- evalMaybe (sourceText ((if marked then ByteString.pack [0xEF, 0xBB, 0xBF] else "") <> encodeUtf8 (before <> placed <> after)))
    site <- spanBetween before placed
    patched <- evalEither (patchSpan text site placed replacement)
    patched === before <> replacement <> after
    replacedSite <- spanBetween before replacement
    fmap (`spanText` replacedSite) (sourceText (encodeUtf8 patched)) === Just (Just replacement)

-- | Replacing the original and then the replacement at its own span with the original gives the source's text again.
patchingBackRestores :: Property
patchingBackRestores = property $ do
    (before, placed, after, replacement) <- forAll ((,,,) <$> genFileText <*> genFileText <*> genFileText <*> genFileText)
    text <- evalMaybe (sourceText (encodeUtf8 (before <> placed <> after)))
    site <- spanBetween before placed
    patched <- evalEither (patchSpan text site placed replacement)
    patchedText <- evalMaybe (sourceText (encodeUtf8 patched))
    replacedSite <- spanBetween before replacement
    patchSpan patchedText replacedSite replacement placed === Right (before <> placed <> after)

-- | A stated original that isn't the text at the span gives the refusal that names the text at the span.
refusesAnotherOriginal :: Property
refusesAnotherOriginal = property $ do
    (before, placed, after, replacement) <- forAll ((,,,) <$> genFileText <*> genFileText <*> genFileText <*> genFileText)
    stated <- forAll (Gen.filter (/= placed) genFileText)
    text <- evalMaybe (sourceText (encodeUtf8 (before <> placed <> after)))
    site <- spanBetween before placed
    patchSpan text site stated replacement === Left (OriginalDiffers placed)

-- | The span from the position after the first text to the position after both texts, as the model computes them.
spanBetween :: Text -> Text -> PropertyT IO SourceSpan
spanBetween before placed = evalEither (sourceSpan startLine startColumn endLine endColumn)
  where
    (startLine, startColumn) = positionAfter before
    (endLine, endColumn) = positionAfter (before <> placed)

spanFrom :: Bounds -> IO SourceSpan
spanFrom (startLine, startColumn, endLine, endColumn) =
    either (\rejection -> assertFailure ("the test expects a rejected span: " <> show rejection)) pure (sourceSpan startLine startColumn endLine endColumn)
