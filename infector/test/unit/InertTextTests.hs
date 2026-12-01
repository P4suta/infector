{-# LANGUAGE OverloadedStrings #-}

-- | Text from outside infector made inert for a terminal.
module InertTextTests (inertTextTests, steeringText, steers) where

import Data.Char (GeneralCategory (Control, Format, LineSeparator, NotAssigned, ParagraphSeparator, PrivateUse, Surrogate), generalCategory, ord, toUpper)
import Data.Text qualified as Text
import Hedgehog (Gen, PropertyT, assert, cover, forAll, property, withTests, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Infector.Core.InertText (LineFeeds (EscapeLineFeeds, KeepLineFeeds), inertText)
import Numeric (showHex)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

inertTextTests :: TestTree
inertTextTests =
    testGroup
        "inert text"
        [ testCase "escapes a terminal's control sequence and keeps a line feed only when the mode keeps line feeds" $
            [inertText mode "red\ESC[31m\nnext" | mode <- [KeepLineFeeds, EscapeLineFeeds]] @?= ["red<U+001B>[31m\nnext", "red<U+001B>[31m<U+000A>next"]
        , testCase "names the code point of a character of each escaped category in at least four uppercase digits" $
            [inertText KeepLineFeeds [character] | (character, _) <- escapes] @?= [escape | (_, escape) <- escapes]
        , testCase "keeps every other character, a backslash and text that resembles an escape included" $
            inertText EscapeLineFeeds "src/Layout.hs \233 \26085\26412 <U+0041> \\ \x1F600" @?= "src/Layout.hs \233 \26085\26412 <U+0041> \\ \x1F600"
        , testProperty "escapes exactly the characters of the escaped categories, and leaves none of them" (withTests 300 (property inert))
        ]
  where
    escapes :: [(Char, Text.Text)]
    escapes =
        [ ('\t', "<U+0009>")
        , ('\r', "<U+000D>")
        , ('\x9B', "<U+009B>")
        , ('\x200E', "<U+200E>")
        , ('\x202E', "<U+202E>")
        , ('\x2028', "<U+2028>")
        , ('\x2029', "<U+2029>")
        , ('\xDCFF', "<U+DCFF>")
        , ('\xE000', "<U+E000>")
        , ('\xF0000', "<U+F0000>")
        , ('\xFFFF', "<U+FFFF>")
        , ('\x10FFFF', "<U+10FFFF>")
        ]

-- | Whether a character belongs to Unicode's general categories Cc, Cf, Zl, Zp, Cs, Co, or Cn, which can steer a terminal.
steers :: Char -> Bool
steers character = generalCategory character `elem` [Control, Format, LineSeparator, ParagraphSeparator, Surrogate, PrivateUse, NotAssigned]

-- | Text of any code points, with every category that can steer a terminal and the line feed among them often.
steeringText :: Gen String
steeringText =
    Gen.list (Range.linear 0 24) $
        Gen.frequency
            [ (8, Gen.enumBounded)
            , (2, Gen.element ['\n', '\ESC', '\t', '\r', '\x7F', '\x9B'])
            , (1, Gen.element ['\x200E', '\x202E', '\x2066', '\xFEFF'])
            , (1, Gen.element ['\x2028', '\x2029'])
            , (1, Gen.enum '\xD800' '\xDFFF')
            , (1, Gen.enum '\xE000' '\xF8FF')
            , (1, Gen.element ['\xFFFE', '\xFFFF', '\x10FFFF'])
            , (4, Gen.element ("abc/. " :: String))
            ]

-- | The escape of each steering character, by a model of the format, and the absence of steering characters in the result.
inert :: PropertyT IO ()
inert = do
    text <- forAll steeringText
    mode <- forAll (Gen.element [KeepLineFeeds, EscapeLineFeeds])
    cover 5 "a control character other than the line feed" (any (\character -> generalCategory character == Control && character /= '\n') text)
    cover 5 "a line feed" ('\n' `elem` text)
    cover 5 "a format character" (any ((== Format) . generalCategory) text)
    cover 5 "a line or paragraph separator" (any (`elem` ['\x2028', '\x2029']) text)
    cover 5 "a surrogate" (any ((== Surrogate) . generalCategory) text)
    cover 5 "a private-use character" (any ((== PrivateUse) . generalCategory) text)
    cover 5 "an unassigned character" (any ((== NotAssigned) . generalCategory) text)
    let result :: Text.Text
        result = inertText mode text
    result === Text.pack (concatMap (model mode) text)
    assert (Text.all (\character -> not (steers character) || (character == '\n' && mode == KeepLineFeeds)) result)
  where
    model :: LineFeeds -> Char -> String
    model mode character
        | character == '\n' && mode == KeepLineFeeds = [character]
        | steers character = "<U+" <> pad (map toUpper (showHex (ord character) "")) <> ">"
        | otherwise = [character]

    pad :: String -> String
    pad digits = replicate (4 - length digits) '0' <> digits
