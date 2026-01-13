module Lec18 where

import Control.Applicative
import Data.List

--import Parser  -- download this from Sakai -> Resources -> Lecture Slides

data RE sym
    = RSym sym
    | REps
    | RZero
    | RStar (RE sym)
    | RPlus (RE sym)
    | RSeq (RE sym) (RE sym)
    | RAlt (RE sym) (RE sym)
    deriving (Show, Eq)

-- first implementation
match :: (Eq sym) => RE sym -> [sym] -> Bool
match (RSym c)   [s] = c == s
match REps       []  = True
match (RAlt a b) str = match a str || match b str
match (RSeq a b) str = someSplit (match a) (match b) str
match (RStar a)  str = matchStar a str
match (RPlus a)  str = someSplit (match a) (matchStar a) str
match _          _   = False

someSplit f g = any (\(u,v) -> f u && g v) . splits

splits :: [a] -> [([a],[a])]
splits []     = [([],[])]
splits (x:xs) = ([],x:xs) : [ (x:u,v) | (u,v) <- splits xs ]

matchStar a [] = True
matchStar a (c:cs) = someSplit (match a . (c:)) (matchStar a) cs


-- second implementation
matchPrefix :: (Eq sym) => RE sym -> [sym] -> Bool
matchPrefix re = any (null . snd) . suffixes re


suffixes :: (Eq sym) => RE sym -> [sym] -> [(Bool,[sym])]
suffixes (RSym s) (c:cs) | c == s = [(True, cs)]
suffixes REps     str     = [(False, str)]
suffixes (RAlt a b) str = suffixes a str ++ suffixes b str
suffixes (RSeq a b) str =
    [ (p||q, l2) | (p,l1) <- suffixes a str, (q,l2) <- suffixes b l1 ]
suffixes (RStar a) str = (False, str) :
    [ (True, l2) | (True,l1) <- suffixes a str, (_, l2) <- suffixes (RStar a) l1 ]
suffixes (RPlus a) str = suffixes (RSeq a (RStar a)) str
suffixes _ _ = []



-- print regular expressions in a more readable way
pprint :: (Show sym) => RE sym -> IO ()
pprint r = putStrLn (pretty r)

-- convert regular expression to more readable string
pretty :: (Show sym) => RE sym -> String
pretty r = prettys 0 r ""

 
prettys :: (Show sym) => Int -> RE sym -> ShowS
prettys _ (RSym s) = shows s
prettys _ REps = showChar 'e'
prettys _ RZero = showChar '0'
prettys _ (RStar a) = prettys 2 a . showChar '*'
prettys _ (RPlus a) = prettys 2 a . showChar '+'
prettys n (RSeq a b) = showParen (n > 1) (prettys 1 a . showChar ' ' . prettys 1 b)
prettys n (RAlt a b) = showParen (n > 0) (prettys 0 a . showString " | " . prettys 0 b)


-- parser for regular expressions (over characters)
--
-- To ease typing, we will use + for repeat once or more, e for epsilon, and 0
-- for empty set.
--
-- Lec18> parseRE "(e|0)+"
-- Just (RPlus (RAlt REps RZero))
-- *Lec18> parseRE "(a*b)(c|d)"
-- Just (RSeq (RSeq (RStar (RSym 'a')) (RSym 'b')) (RAlt (RSym 'c') (RSym 'd')))
--
-- (note that this parser can't parse the output from pretty)
{-
parseRE :: String -> Maybe (RE Char)
parseRE = parse pRE


-- RE3 ::= Symbol | "e" | "0" | "(" RE ")"
-- RE2 ::= RE2 "*" | RE2 "+" | RE3
-- RE1 ::= RE2 RE1 | RE2
-- RE  ::= RE1 "|" RE | RE1 


pRE3 = RSym <$> (pWS *> pWhen (not . flip elem "*+()e0|"))
    <|> pure REps <* pKW "e"
    <|> pure RZero <* pKW "0"
    <|> pKW "(" *> pRE <* pKW ")"

pStar = pure RStar <* pKW "*" 
    <|> pure RPlus <* pKW "+"

pRE2 = foldl' (flip ($)) <$> pRE3 <*> many pStar

pRE1 = RSeq <$> pRE2 <*> pRE1
    <|> pRE2

pRE = RAlt <$> pRE1 <* pKW "|" <*> pRE
    <|> pRE1
-}
