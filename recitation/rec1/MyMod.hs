module MyMod where
foo :: Int -> Int
foo n = (n*n) + 3

bar :: (Int -> Int) -> Int -> [Int]
bar f1 n = (map f1 [1..n])
