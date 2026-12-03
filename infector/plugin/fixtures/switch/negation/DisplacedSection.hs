{-# LANGUAGE NegativeLiterals #-}

module DisplacedSection (note, shiftedSection) where

note :: String
note = "abcdefghijklmn+1"
shiftedSection :: [Int] -> [Int]
{-# LINE 6 "fixtures/switch/negation/DisplacedSection.hs" #-}
shiftedSection = map (+1)
