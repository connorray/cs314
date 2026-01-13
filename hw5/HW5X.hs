{-# LANGUAGE StandaloneDeriving, UndecidableInstances #-}

module HW5X where

import HW5

data GRose c a = GNode a (c (GRose c a))

deriving instance (Show a, Show (c (GRose c a))) => Show (GRose c a)
deriving instance (Eq a, Eq (c (GRose c a))) => Eq (GRose c a)

-- unfortunately i cannot think of how to make the Rose tree a genrose tree fully correctly
-- i either get duplicates or miss the children.
genRose :: Rose a -> GRose [] a
genRose (Node x []) = GNode x []
genRose (Node c (x)) = (GNode c ([genRose x]))
--genRose (Node c (x:xs)) = (GNode c ([genRose x] ++ [genRose (Node c xs)]))

-- same issue as above
ungenRose :: GRose [] a -> Rose a
ungenRose (GNode x []) = Node x []
ungenRose (GNode c (x:xs)) = Node c ([ungenRose x] ++ [ungenRose (GNode c xs)])
