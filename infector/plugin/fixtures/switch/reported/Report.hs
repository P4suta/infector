{- | The report of a fixture's values, which reports an exception itself instead of letting it end the program.
Each report prints one line on standard output: the label, a colon, a space, and the value's rendered text.
A label is a string literal of the fixture, so no exception comes from it, and the report doesn't handle one that does.
For an exception, the line holds @threw@ and the exception's type after the colon and the space.
An 'ErrorCall' adds a colon, a space, and its message, and no other exception adds its text, since other texts can hold a source position.
The report forces the complete line, the message of an 'ErrorCall' included, before it prints anything.
When forcing that message throws, the line holds the type alone, as in @label: threw ErrorCall@, and the program goes on with the next report.

A fixture of the sweeps writes its observations to standard output alone, through this module, since the oracle can't tell the order between the two streams.
Each value that a fixture of the sweeps observes holds one bottom at most.
GHC's exceptions are imprecise, so a value with two bottoms can throw either of them in two builds of one meaning.
The reporting fixture's error call whose message throws holds two bottoms on purpose, and the second one surfaces only while the report forces the message.
The module needs @base@ alone.
-}
module Report (report) where

import Control.Exception (ErrorCall (ErrorCall), SomeException (SomeException), evaluate, fromException, try)
import Data.Either (fromRight)
import Data.Typeable (typeOf)

-- | Prints one line for this label and value, or for the exception that rendering the value throws.
report :: Show a => String -> a -> IO ()
report label value = do
    rendered <- rendering (label <> ": " <> show value)
    line <- case rendered of
        Right complete -> pure complete
        Left exception -> fromRight (label <> ": threw " <> typeName exception) <$> rendering (label <> ": " <> threw exception)
    putStrLn line

-- | The text with every character evaluated, or the exception that the evaluation throws.
rendering :: String -> IO (Either SomeException String)
rendering text = try (text <$ evaluate (foldr seq () text))

-- | The words for an exception: @threw@, the exception's type, and for an 'ErrorCall' its message.
threw :: SomeException -> String
threw exception = "threw " <> case fromException exception of
    Just (ErrorCall message) -> "ErrorCall: " <> message
    Nothing -> typeName exception

-- | The name of the exception's type.
typeName :: SomeException -> String
typeName (SomeException inner) = show (typeOf inner)
