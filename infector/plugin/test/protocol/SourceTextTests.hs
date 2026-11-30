{-# LANGUAGE OverloadedStrings #-}

{- | The text that a source span covers, compared with positions that GHC 9.14.1 reported and with a model of GHC's position rule.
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
import Hedgehog (Gen, Property, cover, evalEither, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Infector.Protocol.MutantIdentity (SourceSpan, sourceSpan)
import Infector.Protocol.SourceText (sourceText, spanText)
import SourcePositionModel (modelSpanText, modelText, positionAfter, positions)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

sourceTextTests :: TestTree
sourceTextTests = testGroup "spanText" [measuredTests, edgeTests, modelProperties]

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

spanFrom :: Bounds -> IO SourceSpan
spanFrom (startLine, startColumn, endLine, endColumn) =
    either (\rejection -> assertFailure ("the test expects a rejected span: " <> show rejection)) pure (sourceSpan startLine startColumn endLine endColumn)
