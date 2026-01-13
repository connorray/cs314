import Data.List

median :: Integer -> Integer -> Integer -> Integer
median x y z = sort[x, y, z] !! 1

fib :: Integer -> Integer
fib 0 = 1
fib 1 = 1
fib n = if n < 0 then 0 else fib (n-1) + fib (n-2)

fibs :: Integer -> [Integer]
fibs 1 = [1]
fibs n = if n < 1 then [] else map fib [0..n-1]
