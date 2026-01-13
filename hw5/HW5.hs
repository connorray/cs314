module HW5 where

data Tree a = Tip | Bin (Tree a) a (Tree a) deriving (Show, Eq)
data Rose a = Node a [Rose a] deriving (Show, Eq)


fromTree :: Tree a -> [a]
fromTree Tip = []  -- obviously an empty tree is an empty list
-- construct tree recursively left to right
fromTree (Bin l x r) = fromTree l ++ [x] ++ fromTree r


trunc :: Int -> Tree a ->Tree a
-- given an integer x and a tree t
-- if x < 1 then just return empty tree
trunc x Tip = Tip  -- basecase, a Tip has no level
trunc x (Bin l a r) = 
    if x < 1 then Tip  -- another basecase, level of < 1 returns Tip
    else (Bin(trunc (x-1) l) a (trunc (x-1) r))  -- recursive call to next level up on left and right


symmetric :: (Eq a) => Tree a -> Bool
symmetric Tip = True  -- an empty tree is technically symmetric
symmetric (Bin l x r) = symHelper l r
    where  -- this helper checks if we have the same left subtree as right
        symHelper :: (Eq a) => Tree a -> Tree a -> Bool  -- need Eq a for checking the values
        symHelper Tip Tip = True  -- if both subtrees are empty we are symmetric
        symHelper Tip _ = False-- when we get to this case then the shape just doesn't even match up, as in the left subtree may be deeper left then right subtree and vise versa
        symHelper _ Tip = False
        symHelper (Bin a b c) (Bin d e f) = 
            -- check first that the value at this left tree node is equal to the right tree node
            if b == e then symHelper a f && symHelper c d
            else False  -- if they are not equal then the left tree is not a mirror image of the right subtree, although they may be symmetric in shape


sumRose :: (Num a) => Rose a -> a
-- a rose tree with just one level is just the number in that node
sumRose (Node n []) = n
-- otherwise we can just keep adding the node number n and the rest of the rose tree with map and recursion
sumRose (Node n xs) = n + sum (map sumRose xs)


maximumRose :: (Ord a) => Rose a -> a
maximumRose (Node n []) = n  -- the only value in this rose tree is n so return it as max
maximumRose (Node n (x:xs)) =
    -- check which value is larger, the head of the roseTree or the tail, then we return which one is larger and this repeats recursively
    if (maximumRose x) > (maximumRose (Node n xs)) then maximumRose x
    else maximumRose (Node n xs)


sizeRose :: Rose a -> Int
sizeRose (Node _ []) = 1  -- single layer rose tree is size 1
-- add the previous size of the sizeRose of the head of the list with the sizeRose with the remainder of the list
sizeRose (Node n (x:xs)) = sizeRose x + sizeRose (Node n xs)


fanout :: Rose a -> Int
fanout (Node _ []) = 0  -- no children in here
-- need to recurse on the immediate child of the current node as well as the tail of the children list first and get the max of that and then check the max between that and 1 + the length of the tail, since we are missing the head of the list from the first recursion.
fanout (Node n (x:xs)) = max (max (fanout x) (fanout (Node n xs))) (1+length xs)

toRoses :: Tree a -> [Rose a]
-- empty tree can just be empty list in the list of rose trees
toRoses Tip = []
-- return a list of the root of the binary tree with its children list being the concatenation of the left subtree and right subtree
toRoses (Bin l x r) = [Node x (toRoses l ++ toRoses r)]

fromRoses :: [Rose a] -> Tree a
fromRoses [] = Tip  -- Tip is empty so vise versa
-- if we have a lead node in the rose tree then we make the left and right subtrees into Tips and just record the value in the node
fromRoses [Node x []] = Bin Tip x Tip
-- if there is a populated list in the rose tree node currently, then we must recursively call this function on the head of the children as well as the tail
fromRoses [Node x (c:cs)] = (Bin (fromRoses [c]) x (fromRoses cs))

