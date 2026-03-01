{-
CISC 360 Assignment 2
Name: Liam Weeks
Date: 2026-02-24
-}

import Data.Char;

{-
Q1: Rewrite + Divisible by. rewrite will duplicate a character if it satisfies a predicate
    The predicate needs to be provided in form of a function/lambda to rewrite. In this case,
    divisible_by is the function.
-}

divisible_by :: Int -> Char -> Bool
{- Checks if the ASCII code of ch is divisible by n. Used as a helper function for rewrite() -}
divisible_by n ch = (ord ch) `mod` n == 0

rewrite :: (Char -> Bool) -> String -> String
{- Duplicates each character in a string if it follows a certain rule -}
rewrite rule [] = []
rewrite rule (x:xs) = if rule x then x : x : rewrite rule xs else x : rewrite rule xs



{-
Q2: List Compare: Returns true if for each element in lists x and y, x[i] < y[i]
-}

listCompare :: ([Int], [Int]) -> [Bool]
{- Checks if array0[i] < array1[i]. If lists are uneven lengths, return False for the rest of the elements in the longer list -}
listCompare ([], []) = []
listCompare (x:xs, y:ys) = (x < y) : listCompare(xs, ys)
listCompare (_, y:ys) = False : listCompare ([], ys)
listCompare (x:xs, _) = False : listCompare (xs, [])

{-
Q3: Sum Elements: Sum the elements in a list. This implementation uses the Num typeclass so that it can sum
integers, floats, concatenate strings. Anything under the sun
-}
mySum :: Num a => [a] -> a
{- Assume we only accept integers-}
mySum [] = 0
mySum (x:xs) = x + mySum xs

{-
Q4: Remove Last Two Elements. Removes the last two elements if the list is only two elements
    long, return a new list. The init function returns everything except the last element of the list
-}
removeLastTwo :: [a] -> [a]
removeLastTwo a 
    | length a < 2 = []
    | otherwise = init (init a)


{-
Q5: Count the elements of a list. The idea is to iterate through the list and add 1 for all elements
-}

countElements :: [a] -> Integer
countElements [] = 0
countElements (_: xs) = 1 + countElements xs


{-
Q6: myReverse. Concatenate the body of the list to the head over and over again (body + Head) -> (a_3, a_2, a_1, a_0)
-}
myReverse :: [a] -> [a]
myReverse [] = []
myReverse (x: xs) = myReverse xs ++ [x]

{-
Q7: Filter Even Numbers. Test each element. If the element is even, then append it to the result of the
recursive calls to the keepEven function
-}
keepEven :: [Int] -> [Int]
keepEven [] = []
keepEven (x : xs) = if even x then x : keepEven xs else keepEven xs

{-
Q8: Apply Twice. Take a lambda or a function as input and then apply it to a value twice.
-}
applyTwice :: (a -> a) -> a -> a
applyTwice f n = f (f n)

{-
Q9: myMap: Apply a given function to every value in a list. Make a new list with all the results
-}
myMap :: (a -> b) -> [a] -> [b]
myMap f [] = []
myMap f (x:xs) = f x : myMap f xs

{-
Q10: Filter. Select an element from a list if it satisfies a predicate.
-}
myFilter :: (a -> Bool) -> [a] -> [a]
myFilter _ [] = []
myFilter f (x : xs) = if f x then x : myFilter f xs else myFilter f xs

{-
Q11: Duplicate Letters: Duplicate each letter in a string
-}
letterDuper :: [a] -> [a]
letterDuper [] = []
letterDuper (x: xs) = x : x : letterDuper xs

{-
Q12: Conditional Re-write. Rewrite a character in a string if it satisfies some predicate
-}

rewriteCond :: (Char -> Bool) -> String -> String
{- Duplicates each character in a string if it follows a certain rule -}
rewriteCond rule [] = []
rewriteCond rule (x:xs) = if rule x then x : x : rewriteCond rule xs else x : rewriteCond rule xs

isVowel :: Char -> Bool
isVowel letter = letter `elem` "aeiouy"

main :: IO ()
main = do
  -- Q1: divisible_by and rewrite
  print (divisible_by 2 'A')          -- False (65)
  print (divisible_by 5 'Z')          -- True  (90)
  print (rewrite (divisible_by 5) "Hello") -- duplicates chars divisible by 5

  -- Q2: listCompare
  print (listCompare ([1,2,3], [3,2,1]))   -- [True, False, False]
  print (listCompare ([1,2], [3,4,5]))     -- [True, True, False]
  print (listCompare ([], []))             -- []
  print (listCompare ([1,2,3], []))        -- [False, False, False]

  -- Q3: mySum
  print (mySum [1,2,3,4,5])   -- 15
  print (mySum ([] :: [Int])) -- 0

  -- Q4: removeLastTwo
  print (removeLastTwo [1,2,3,4,5])  -- [1,2,3]
  print (removeLastTwo [1,2])        -- []
  print (removeLastTwo [1])          -- [1]
  print (removeLastTwo ([] :: [Int]))-- []

  -- Q5: countElements
  print (countElements [1,2,3])       -- 3
  print (countElements ([] :: [Int])) -- 0

  -- Q6: myReverse
  print (myReverse [1,2,3])   -- [3,2,1]
  print (myReverse "hello")   -- "olleh"

  -- Q7: keepEven
  print (keepEven [1,2,3,4,5,6]) -- [2,4,6]
  print (keepEven [1,3,5])       -- []
  print (keepEven [])            -- []

  -- Q8: applyTwice
  print (applyTwice (+3) 10)     -- 16
  print (applyTwice (*2) 3)      -- 12
  print (applyTwice reverse "hello") -- "hello"

  -- Q9: myMap
  print (myMap (*2) [1,2,3])     -- [2,4,6]
  print (myMap even [1,2,3,4])   -- [False,True,False,True]

  -- Q10: myFilter
  print (myFilter even [1,2,3,4,5,6]) -- [2,4,6]
  print (myFilter (>3) [1,2,3,4,5])   -- [4,5]

  -- Q11: letterDuper
  print (letterDuper "abc")   -- "aabbcc"
  print (letterDuper [1,2,3]) -- [1,1,2,2,3,3]

  -- Q12: rewriteCond and isVowel
  print (isVowel 'a')               -- True
  print (isVowel 'b')               -- False
  print (rewriteCond isVowel "hello") -- "hheelllo"
  print (rewriteCond isVowel "")      -- ""