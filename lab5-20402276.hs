{-
Assignment: Lab 5
Name: Liam Weeks
Student ID: 20402276
-}
import Prelude hiding (and, concat, replicate, (!!), elem)

-- Q1
and::[Bool] -> Bool
and [] = True
and (x:xs) = x && and xs

-- Q2
concat :: [[a]] -> [a]
concat [] = []
concat (x: xs) = x ++ concat xs

-- Q3
replicate :: Int -> a -> [a]
replicate 0 _ = []
replicate n x = x : (replicate (n-1) x)


-- Q4
(!!) :: [a] -> Int -> a
(!!) (x: xs) 0 = x
(!!) (x: xs) i = (!!) xs (i - 1) 


-- Q5
elem :: Eq a  => a  -> [a] -> Bool
elem a (x: xs) = (a == x) || elem a xs

-- Q6
merge :: Ord a  =>  [a] -> [a] -> [a]
merge [] b = b
merge a [] = a
merge (a: as) (b: bs) = if a < b then a : merge as (b: bs) else b :  merge (a: as) bs


-- Q6
msort :: Ord a => [a] -> [a]
msort list = if length list == 1 then list else let mid = (length list) `div` 2 in let right = msort (drop mid list) in let left = msort (take mid list) in merge (msort left) (msort right)

