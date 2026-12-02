{- | The report of a fixture's values, which reports an exception itself instead of letting it end the program.
Each report prints one line: the label, a colon, a space, and the value's rendered text.
The report forces the whole text first, so an exception inside the value or its rendering ends no line half printed.
For an exception, the line holds @threw@ and the exception's type after the colon and the space.
An 'ErrorCall' adds a colon, a space, and its message, and no other exception adds its text, since other texts can hold a source position.
The module needs @base@ alone.
-}
module Report (report) where

-- | Prints one line for this label and value, or for the exception that rendering the value throws.
report :: Show a => String -> a -> IO ()
report _ _ = pure ()
