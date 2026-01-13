data Point = Point { x :: Double,
                     y :: Double,
                     z :: Double } deriving (Eq, Show)

dist :: Point->Point->Double
dist a b = sqrt ((x a - x b)^2 + 
                   (y a - y b)^2 + 
                   (z a - z b)^2)

projXY :: Point->Point
projXY a = Point { x = x a, y = y a, z = 0.0 }


test_p1 = Point { x = 4.0, y = 4.0, z = 4.0 }
test_p2 = Point { x = 6.0, y = 6.0, z = 6.0 }
