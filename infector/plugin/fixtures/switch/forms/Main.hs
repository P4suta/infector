module Main (main) where

import Forms (
    alternative,
    applied,
    conditional,
    functionSum,
    guardSize,
    infixOperand,
    lambdaBody,
    lambdaCase,
    letBody,
    letStep,
    nestedStep,
    parenthesised,
    scrutinised,
    variableSum,
    whereStep,
 )
import LexicalSection (decremented)
import Monomorphic (offsetStep)

main :: IO ()
main =
    mapM_
        putStrLn
        [ "top-level function: " <> show (functionSum 3 2)
        , "top-level variable: " <> show variableSum
        , "guard: " <> guardSize 10
        , "where binding: " <> show (whereStep 7)
        , "let binding: " <> show (letStep 7)
        , "nested bindings: " <> show (nestedStep 7)
        , "function application: " <> show (applied 3)
        , "infix operand: " <> show (infixOperand 4)
        , "parentheses: " <> show (parenthesised 7)
        , "if: " <> show (conditional 5)
        , "case scrutinee: " <> scrutinised 4
        , "case alternative: " <> show (alternative 5)
        , "let body: " <> show (letBody 3)
        , "lambda body: " <> show (lambdaBody 7)
        , "lambda case: " <> show (lambdaCase 5)
        , "where binding without generalisation: " <> show (offsetStep 2 5)
        , "right section of minus: " <> show (decremented [5, 6])
        , "expression signatures: " <> show (annotated 0)
        ]

annotated :: Int -> (Bool, Integer)
annotated n =
    ( (fromIntegral n - 1 :: Word) == maxBound
    , ((+) :: Integer -> Integer -> Integer) 10 3
    )
