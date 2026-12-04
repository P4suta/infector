The code block includes a macro operand and a macro named like a replacement.

\begin{code}
{-# LANGUAGE CPP #-}
module LiterateCpp (shift, total) where

#define OFFSET 3
#define product sum

shift :: Int -> Int
shift n = n + OFFSET

total :: [Int] -> Int
total values = sum values
\end{code}
