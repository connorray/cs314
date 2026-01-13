import Data.List
import Data.Maybe

newtype Natural = Nat Integer deriving(Show)

nat :: Integer -> Maybe Natural
nat n
    | n < 0 = Nothing
    | otherwise = Just (Nat n)

fromNat :: Natural -> Integer
fromNat (Nat a) = a

zero = Nat 0
succ (Nat n) = Nat (n+1)

add :: Natural -> Natural -> Natural
add (Nat a) (Nat b) = Nat (a + b)

sumNat :: [Natural] -> Natural
sumNat l = Nat sum (map (\x -> fromNat x) l)
