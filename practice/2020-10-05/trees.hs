import Data.List


-- binary tree
data Tree a = Tip | Bin (Tree a) a (Tree a) deriving(Show, Eq)

-- rose tree
data Rose a = Node a [Rose a] deriving (Show, Eq)

-- recursive functions will have a simple form:
    -- a base case for the empty tree
    -- a function combining the root value with the answers from the left and right subtrees

sumTree Tip = 0
sumTree (Bin l x r) = sumTree l + x + sumTree r

height Tip = 0
height (Bin l x r) = 1 + max (height l) (height r)

foldTree :: (b -> a -> b -> b) -> b -> Tree a -> b
foldTree f z Tip = z
foldTree f z (Bin l x r) = f (foldTree f z l) x (foldTree f z r)

unfoldTree :: (a -> Maybe (a,b,a)) -> a -> Tree b
unfoldTree f a =
    case f a of
        Nothing -> Tip
        Just (l,x,r) -> Bin (unfoldTree f l) x (unfoldTree f r)

bstSearch :: Ord t => t -> Tree t -> Bool
bstSearch a = foldTree check False
    where
    check l x r = 
        case compare a x of
            LT -> l
            EQ -> True
            GT -> r

insertT :: Ord a => a -> Tree a -> Tree a
insertT a Tip = Bin Tip a Tip
insertT a (Bin l x r) =
    case compare a x of
        LT -> Bin (insertT a l) x r
        EQ -> Bin l x r
        GT -> Bin l x (insertT a r)

andTree, orTree :: Tree Bool -> Bool
andTree = foldTree (\l x r -> x && l && r) True
orTree = foldTree (\l x r -> x || l || r) False

mapTree :: (a -> b) -> Tree a -> Tree b
mapTree f Tip = Tip
mapTree f (Bin l x r) = Bin (mapTree f l) (f x) (mapTree f r)

mapTree2 f = foldTree (\l x r -> Bin l (f x) r) Tip

mapTree3 f = unfoldTree work
    where
    work Tip = Nothing
    work (Bin l x r) = Just (l, f x, r)

-- lecture 12
{-data BSTStatus a
    = Invalid
    | Empty
    | Valid a a

isBST = judge . foldTree check Empty
    where
    judge Invalid = False
    judge _ = True

    check (Valid lmin lmax) x (Valid rmin rmax) | lmax < x && x < rmin = Valid lmin rmax
    check (Valid lmin lmax) x Empty | lmax < x = Valid lmin x
    check Empty x (Valid rmin rmax) | x < rmin = Valid x rmax
    check Empty x Empty = Valid x x
    check _ _ _ = Invalid
-}

data Bracket a = Bot | Val a | Top deriving (Eq, Ord)

isBST4 t = between Bot Top t
    where
    between lo hi Tip = True
    between lo hi (Bin l x r)
        = lo < mid && mid < hi && between lo mid l && between mid hi r
        where mid = Val x


number :: Tree a -> Tree (Int, a)
number t = fst (numberFrom t 0)

numberFrom :: Tree a -> Int -> (Tree (Int, a), Int)
numberFrom Tip n = (Tip, n)
numberFrom (Bin l x r) n0 = (Bin l' (n1, x) r', n2)
    where
    (l', n1) = numberFrom l n0
    (r', n2) = numberFrom r (n1 + 1)


sumRose (Node x cs) = x + sum (map sumRose cs)

heightRose (Node _ []) = 1
heightRose (Node _ cs) = 1 + maximum (map heightRose cs)

leftMostRose (Node x []) = x
leftMostRose (Node _ (c:_)) = leftMostRose c

foldRose :: (a -> [b] -> b) -> Rose a -> b
foldRose f (Node x cs) = f x (map (foldRose f) cs)  -- foldRose is called partially

unfoldRose :: (b -> (a, [b])) -> b -> Rose a
unfoldRose f b = Node x (map (unfoldRose f) bs)
    where (x, bs) = f b

mapRose :: (a -> b) -> Rose a -> Rose b
mapRose f (Node x cs) = Node (f x) (map (mapRose f) cs)

-- generalized Rose Trees
--data GRose c a = GNode a (c (GRose c a)) deriving(Show, Eq)  -- a higher kinded type
-- GRose [] a is isomorphic to Rose a

{-
class Functor f where
    fmap :: (a -> b) -> f a -> f b

instance Functor [] where
    fmap = map

instance Functor Maybe where
    fmap f Nothing = Nothing
    fmap f (Just x) = Just (f x)

instance Functor Tree where
    fmap f Tip = Tip
    fmap f (Bin l x r) = Bin (fmap f l) (f x) (fmap f r)

instance Functor Rose where
    fmap f (Node x cs) = Node (f x) (map (fmap f) cs)

instance (Functor c) => Functor (GRose c) where
    fmap = mapGRose
-}
