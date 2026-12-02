module DashField (Dash (..), dashSum) where

data Dash = Dash {(-.) :: Int -> Int -> Int}

dashSum :: Int -> Int -> Int
dashSum a b = a + b
