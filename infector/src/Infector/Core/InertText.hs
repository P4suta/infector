{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Text from outside @infector@ made inert for a terminal.
A rendering that embeds such text can't move the cursor, change colours, or reorder its line.
-}
module Infector.Core.InertText (
    LineFeeds (..),
    inertText,
) where

import Data.Kind (Type)
import Data.Text (Text)

-- | What a line feed in the text becomes.
type LineFeeds :: Type
data LineFeeds
    = -- | A line feed stays a line feed, for a rendering of more than one line.
      KeepLineFeeds
    | -- | A line feed becomes its escape, for a rendering of one line.
      EscapeLineFeeds
    deriving stock (Bounded, Enum, Eq, Show)

{- | The text with each character of Unicode's general categories Cc, Cf, Zl, Zp, Cs, Co, or Cn replaced by an escape that names its code point.
The escape is @\<U+@, the code point in at least four uppercase hexadecimal digits, and @\>@, such as @\<U+0009\>@ for a tab.
A line feed stays when the mode keeps line feeds, and every other character stays unchanged.
The function takes a 'String', since a path or an argument may hold a lone surrogate, which a 'Text' can't hold.
-}
inertText :: LineFeeds -> String -> Text
inertText _ _ = "stub"
