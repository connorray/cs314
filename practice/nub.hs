import qualified Data.Set as Set
import Data.List
import Data.Maybe

nub1 [] = []
nub1 (a:as) = a : nub1 (filter (/= a) as)

altnub [] = []
altnub (a:as) = a : filter (/= a) (altnub as)

nub2 l = map head . group . sort $ l

nub3 list = work Set.empty list
    where
    work seen (a:as)
        | Set.member a seen = work seen as
        | otherwise = a : work (Set.insert a seen) as
    work seen [] = []

nubunfold = unfoldr work
    where
    work (a:as) = Just (a, filter (/= a) as)
    work [] = Nothing
