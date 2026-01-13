data Poly a = Poly [a] deriving(Show, Eq)


coeffs :: (Eq a, Num a) => [a] -> Poly a
coeffs xs =
    if xs == [] || xs == [0] 
        then Poly([])
    else if last xs == 0 
        then coeffs (init xs)
    else Poly(xs)


at :: (Eq a, Floating a, Enum a) => Poly a -> a -> a
at (Poly l) x =
    if l == [] || x == 0
        then 0
    else
        sumList (zipWith (*) (zipWith (\a b -> a ** b) (replicate (length l) x) [0..]) l)
        where
            sumList [] = 0
            sumList (x:xs) = x + sumList xs


add :: (Eq a, Num a) => Poly a -> Poly a -> Poly a
add (Poly a) (Poly b) =
    if length(a) == length(b)
        then coeffs (zipWith (\x y -> x + y) a b)
    else if length(a) > length(b) 
        then coeffs (zipWith (\x y -> x + y) a (b ++ (replicate (length (a) - length (b)) 0)))
    else
        coeffs (zipWith (\x y -> x + y) (a ++ (replicate (length (b) - length (a)) 0)) b)


--start of new code for HW4

neg :: (Eq a, Num a) => Poly a -> Poly a
neg (Poly l) = 
    if l == []
        then Poly[]
    else if l == [0]
        then Poly[0]
    else
        Poly(map (negHelper) l)
        where
        negHelper x
            | x == 0 = 0
            | otherwise = x * (-1)


-- some helper functions that I thought would be useful
turnToDoubleList (Poly a) = a
getHeadP a = a !! 0
getTailP a = coeffs $ drop 1 a
addZerosLeft n a = replicate n 0 ++ a
-- end of helper functions

mult :: (Num a, Eq a) => Poly a -> Poly a -> Poly a
mult (Poly []) _ = Poly[0]
mult (Poly [0]) _ = Poly[0]
mult _ (Poly []) = Poly[0]
mult _ (Poly [0]) = Poly[0]
mult (Poly a) (Poly b) =
   (coeffs $ map((getHeadP a)*) b) `add` (coeffs $ addZerosLeft 1 (turnToDoubleList (mult (getTailP a) (coeffs b))))

-- constant x
x :: Num a => Poly a
x = Poly[0,1]

-- constant y
y :: (Num a, Eq a) => Poly (Poly a)
y = Poly [x]

-- part 2
instance (Num a, Eq a) => Num (Poly a) where
    (+) = add
    negate = neg
    (*) = mult
    fromInteger 0 = Poly []
    fromInteger n = Poly [fromInteger n]
    abs = error "No abs for Poly"
    signum = error "No signum for Poly"

