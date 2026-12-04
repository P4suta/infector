The prose contains an example, n + 100.

> module Bird (adjacent, step) where
>
> step :: Int -> Int
> step n = n + 1
>
> adjacent :: Int -> Int
> adjacent n = case n of { value -> value
>+ 1 }
