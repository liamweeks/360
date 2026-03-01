
{-
Name: Liam Weeks
Student ID: 20402276

Q1.

    1) (\x -> 6)
    The lambda function has one arithmetic step. It simplifies to 6


    2) (\x -> (\y -> y + 1)) 5
    (5 -> (\y => y + 1)) The value 5 is substituted in place of x through a functional step.
    (5 -> 5 + 1) The value 5 is substituted in place of y via a functional step.
    6 The arithmetic step is evaluated to produce the result.


    3) (\f -> f 0) (\x -> x)
    (\x -> x) -> ((\x -> x) 0) The (\x -> x) lambda function is a value which can be substituted into another lambda.
    (\x -> x) 0 The expression is simplified.
    0 -> 0 (0 is substituted in for x)
    0 The expressed is evaluated.


-}

a = 2
main :: IO()
main = do
    let result = let b = 4 in let c = 6 in a + b * c
    print result