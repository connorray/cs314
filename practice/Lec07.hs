module Lec07 where

import Data.Char
import Data.Function
import Data.List
import Data.Maybe
import Data.Ord

type RUID = Integer

data Name = N String String deriving (Show, Eq, Ord)

data Degree = Masters | PhD deriving (Show)

data Student
    = Undergraduate Name (Maybe RUID)
    | Graduate Name (Maybe RUID) Degree
    deriving (Show)

johnDoe = Undergraduate (N "John" "Doe") (Just 12345)
aliceExternal = Undergraduate (N "Alice" "External") Nothing
bobGrader = Graduate (N "Bob" "Grader") (Just 10) PhD

data TenureStatus = Tenured | TensureTrack | NTT | PTL deriving (Show)

data Professor = Prof Name TenureStatus deriving (Show)

data Course = ClassData [Either Professor Student] [Student] deriving (Show)


--

roster = johnDoe : aliceExternal : bobGrader :
    [ Undergraduate (N "Jimmy" "James") (Just 1)
    , Undergraduate (N "Eve" "Example") (Just 2)
    , Undergraduate (N "Suspicious" "Duplicate") (Just 2)
    , Undergraduate (N "Dan" "Spaceman") (Just 1969)
    , Graduate (N "Mark" "Papers") (Just 1000) Masters
    ]


isPhD (Graduate _ _ PhD) = True
isPhD _                  = False

onlyPhD (Graduate name ruid PhD) = Just (Graduate name ruid PhD)
onlyPhD _                        = Nothing

undergradData :: Student -> Maybe (Name, Maybe RUID)
undergradData (Undergraduate name ruid) = Just (name, ruid)
undergradData _                         = Nothing

hasRUID (Undergraduate _ (Just _))   = True
hasRUID (Graduate      _ (Just _) _) = True
hasRUID _                            = False

studentNameAndRUID :: Student -> (Name, RUID)
studentNameAndRUID (Undergraduate name (Just ruid))   = (name, ruid)
studentNameAndRUID (Graduate      name (Just ruid) _) = (name, ruid)
studentNameAndRUID _                                  = error "Oops! No RUID!"

studentWithRUID :: Student -> Maybe (Name, RUID)
studentWithRUID (Undergraduate name (Just ruid))   = Just (name, ruid)
studentWithRUID (Graduate      name (Just ruid) _) = Just (name, ruid)
studentWithRUID _                                  = Nothing


comparingRUID :: Student -> Student -> Ordering
comparingRUID (Undergraduate _ r1) (Undergraduate _ r2) = compare r1 r2
comparingRUID (Undergraduate _ r1) (Graduate _ r2 _)    = compare r1 r2
comparingRUID (Graduate _ r1 _)    (Undergraduate _ r2) = compare r1 r2
comparingRUID (Graduate _ r1 _)    (Graduate _ r2 _)    = compare r1 r2


studentRUID :: Student -> Maybe RUID
studentRUID (Undergraduate _ r)   = r
studentRUID (Graduate      _ r _) = r

studentName :: Student -> Name
studentName (Undergraduate n _)   = n
studentName (Graduate      n _ _) = n


lastThenFirst :: Name -> Name -> Ordering
lastThenFirst (N f1 l1) (N f2 l2) =
    case comparing (map toUpper) l1 l2 of
        EQ -> comparing (map toUpper) f1 f2
        o  -> o

normalizedLastFirst :: Name -> (String, String)
normalizedLastFirst (N f l) = (map toUpper l, map toUpper f)



-- Determine whether every student in the list has a unique RUID
-- (read from the bottom up)
uniqueRUIDs :: [Student] -> Bool
uniqueRUIDs
    = all (== 1)        -- make sure each RUID occurs once
    . map length        -- count occurrences of each RUID
    . group             -- collect identical RUIDs
    . sort              -- sort list of RUIDs
    . catMaybes         -- eliminate students with no RUID
    . map studentRUID   -- extract Maybe RUID for each student
    
    
-- Determine every student who has the same RUID as another
-- (This will include students with no RUID, if more than one)
duplicateRUIDs :: [Student] -> [Student]
duplicateRUIDs
    = concat                            -- combine all remaining groups
    . filter (\l -> length l > 1)       -- keep groups with more than one student
    . groupBy ((==) `on` studentRUID)   -- collect students with the same RUID
    . sortBy (comparing studentRUID)    -- sort in order of RUID
