{-# LANGUAGE PatternSynonyms #-}

module Local (different, swappedName) where

import Prelude (Bool(True))
import qualified Prelude as P

data Flag = On

pattern False :: Flag
pattern False = On

different :: Bool
different = True

swappedName :: Bool
swappedName = case False of
    On -> P.False
