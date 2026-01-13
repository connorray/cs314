oddsquare n = (func1 n)^2
    where
    func1 m
        |(m `mod` 2 == 0) = m
        | otherwise = m + 1


func n
    |(n < 0) = "Invalid"
    | otherwise = "Valid"


func2 n
    |(n < 0) || (n == 0) = []
    | otherwise = take n [1..]


func3 f2 n
    | (n < 0) || (n == 0) = []
    | otherwise = (f2 [1..n])


func4 n
    | (n < 0) || (n == 0) = 0
    | otherwise = (func4 (n - 1)) + n
