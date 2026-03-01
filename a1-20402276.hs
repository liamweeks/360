{-
Name: Liam Weeks
Student ID: 20402276

• I have read the instructions above.
• I will not import unnecessary modules.
• I will strive for simplicity.
• I will test my code.
-}


{-
Define a function isSquare :: Int -> Int -> Bool that returns True iff one number is the square of the other.
Examples:
isSquare 9 3 -- True
isSquare 4 16 -- True
isSquare 5 20 -- False
-}

isSquare :: Int -> Int -> Bool
isSquare x y = (y ^ 2 == x) || (x ^ 2 == y)


{-
Write a recursive function countdown :: Int -> [Int] that takes n and returns a list counting down to
zero.
Examples:
countdown 5 -- [5,4,3,2,1,0]
countdown 0 -- [0]
-}

countdown :: Int -> [Int]
countdown x = reverse [0..x]


{-
Define repeatString :: String -> Int -> String which repeats a string n times.
Examples:
repeatString "ha" 3 -- "hahaha"
repeatString "x" 5 -- "xxxxx"

https://stackoverflow.com/questions/42798257/add-a-element-at-the-end-of-list-in-haskell
https://stackoverflow.com/questions/20246506/in-haskell-how-can-you-multiply-a-string
-}

repeatString :: String -> Int -> String
--repeatString str times = concat (replicate times str)

repeatString str n = if 0 < n then let new = str ++ str in repeatString str (n - 1) else str

{-
Q 4.1
(\x -> x + 2) (3 * 2)
(\x -> x + 2) 5 (arithmetic)
5 + 2 (substitution)
7 (arithmetic)

Q 4.2
(\f -> f 4) (\y -> y * 3)
(\y -> (\y -> y * 3) 4) (substitution)
4 * 3 (substitution)
12 (arithmetic)

Q 4.3
(\a b -> a + b) 10
(10 b -> 10 + b) (substitution)
10 + b (substitution)
error (arithmetic, fails because `b` is not defined)


-}

{-
Q5A
Translate the following Python function into Haskell.
def final_price(price):
return (price - 5) * 1.10
Tasks:
1. Write the equivalent Haskell function.
2. Test with input 50 and confirm it gives 49.5.
(Hint: use type Double for the argument.)
-}
finalPrice :: Double -> Double
finalPrice p = (p - 5) * 1.1



{-
Translate the following Python function into Haskell.
def shipping_cost(weight, express):
base = 5.0
cost = base + weight * 1.2
if express:
cost = cost + 10.0
return cost
Tasks:
1. Write the equivalent Haskell function.
2. Use arguments weight :: Double and express :: Bool.
3. If express is True, add 10 to the cost.
4. Test with:
shippingCost 3.0 True -- 18.6
shippingCost 3.0 False -- 8.6
(Hint: use if ... then ... else ... in Haskell.)
-}


shippingCost :: Double -> Bool -> Double
shippingCost weight express =
    let base = 5 in let cost = base + (weight * 1.2) in if express then cost + 10 else cost 
    