{- | The report of a fixture's values, which reports an exception itself instead of letting it end the program.
Each report prints one line: the label, a colon, a space, and the value's rendered text.
The report forces the whole text first, so an exception inside the value or its rendering ends no line half printed.
For an exception, the line holds @threw@ and the exception's type after the colon and the space.
An 'ErrorCall' adds a colon, a space, and its message, and no other exception adds its text, since other texts can hold a source position.
The module needs @base@ alone.
-}
module Report (report) where

import Control.Exception (ErrorCall (ErrorCall), SomeException (SomeException), evaluate, fromException, try)
import Data.Typeable (typeOf)

-- | Prints one line for this label and value, or for the exception that rendering the value throws.
report :: Show a => String -> a -> IO ()
report label value = do
    rendered <- rendering (show value)
    putStrLn (label <> ": " <> either threw id rendered)

-- | The text with every character evaluated, or the exception that the evaluation throws.
rendering :: String -> IO (Either SomeException String)
rendering text = try (text <$ evaluate (foldr seq () text))

-- | The words for an exception: @threw@, the exception's type, and for an 'ErrorCall' its message.
threw :: SomeException -> String
threw exception = "threw " <> case fromException exception of
    Just (ErrorCall message) -> "ErrorCall: " <> message
    Nothing -> case exception of
        SomeException inner -> show (typeOf inner)
