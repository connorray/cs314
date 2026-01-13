import Data.List
import Control.Applicative
import Data.Char
import Data.Functor.Identity

data Tree a = Tip | Bin (Tree a) a (Tree a) deriving(Show, Eq)

newtype Identity a = Identity a -- from Data.Functor.Identity
runIdentity (Identity x) = x
instance Functor Identity where
 fmap f (Identity x) = Identity (f x)
instance Applicative Identity where
 pure x = Identity x
 Identity f <*> Identity x = Identity (f x)

-- can use State s for operations that read and update an implicit state
data State s a = State (s -> (a,s))

-- fmap f op is an operation that will execute op and apply the function f to its result

--liftA2 :: (Applicative m) => (a -> b -> c) -> m a -> m b -> m c
--liftA2 (,) getLine getLine :: IO (String, String)

--liftA2 (++) getLine getLine :: IO String
--liftA2 (+) (parseInt s1) (parseInt s2) :: Maybe Int

--pure (++) <*> getLine <*> getLine

traverseList :: (Applicative m) => (a -> m b) -> [a] -> m [b]
traverseList f (x:xs) = (:) <$> f x <*> traverseList f xs
traverseList f [] = pure []
traverseTree :: (Applicative m) => (a -> m b) -> Tree a -> m (Tree b)
traverseTree f (Bin l x r) = Bin <$> traverseTree f l <*> f x <*> traverseTree f r
traverseTree f Tip = pure Tip

toString :: (Applicative m) => (Int -> m String) -> [Int] -> m String
toString handler [] = pure []
toString handler (b:bs)
 | b > 0 && b < 128 = fmap (chr b :) (toString handler bs)
 | otherwise = (++) <$> handler b <*> toString handler bs
toString_check :: [Int] -> Maybe String
toString_check = toString (\_ -> Nothing)
toString_ignore :: [Int] -> String
toString_ignore bs = runIdentity (toString (\_ -> pure "") bs)
toString_replace :: [Int] -> String
toString_replace bs = runIdentity (toString (\_ -> pure "?") bs)
toString_collect :: [Int] -> (String, [Int])
toString_collect bs = runState (toString h bs) []
 where h bad = State (\bads -> ("?", bad : bads))
