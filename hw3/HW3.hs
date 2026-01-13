newtype Poly = Poly [Double] deriving(Show, Eq)


coeffs :: [Double] -> Poly
coeffs xs =
    if xs == [] || xs == [0] 
        then Poly([])
    else if last xs == 0 
        then coeffs (init xs)
    else Poly(xs)


at :: Poly -> Double -> Double
at (Poly l) x =
    if l == [] || x == 0
        then 0
    else
        sumList (zipWith (*) (zipWith (\a b -> a ** b) (replicate (length l) x) [0..]) l)
        where
            sumList [] = 0
            sumList (x:xs) = x + sumList xs


add :: Poly -> Poly -> Poly
add (Poly a) (Poly b) =
    if length(a) == length(b)
        then coeffs (zipWith (\x y -> x + y) a b)
    else if length(a) > length(b) 
        then coeffs (zipWith (\x y -> x + y) a (b ++ (replicate (length (a) - length (b)) 0)))
    else
        coeffs (zipWith (\x y -> x + y) (a ++ (replicate (length (b) - length (a)) 0)) b)
        
