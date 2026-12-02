module NonAscii (label, m1, m3, m4, m5) where

-- Größe, 日本語, 😀 in a comment on an earlier line
label :: String
label = "é𝕥😀"

m1 :: Int -> Int
m1 é = é + 1

m3 :: Int -> Int
m3 𝕥 = 𝕥 + 1

m4 :: Int -> Int
m4 a = length "😀😀" + a

m5 :: Int -> Int
m5 a = length "é日本" + a
