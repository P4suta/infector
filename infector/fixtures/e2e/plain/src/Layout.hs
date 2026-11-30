-- | Sizes of boxes in a text layout.
module Layout (rowWidth, paddedWidth, stackHeight) where

-- | The width of two boxes side by side.
rowWidth :: Int -> Int -> Int
rowWidth left right = left + right

-- | The width of a box with padding on one side.
paddedWidth :: Int -> Int -> Int
paddedWidth content padding = content + padding

-- | The height of two boxes stacked on each other.
stackHeight :: Int -> Int -> Int
stackHeight lower upper = lower + upper
