import Data.List
uniqueMod5 :: [Int] -> Bool
uniqueMod5
    = any (== 1)
    .map length
    .group
    .sort
    .map (\s -> (s `mod` 5))

