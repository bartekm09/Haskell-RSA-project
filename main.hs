-- computes modulus for large numbers
modExp :: Int -> Int -> Int -> Int
modExp base exponent modulus = helper base exponent 1
    where
        helper _ 0 answer = answer
        helper base exponent carry 
            | exponent `mod` 2 == 1 = helper (base ^ 2 `mod` modulus) (exponent `div` 2) (carry * base `mod` modulus)
            | otherwise = helper (base ^ 2 `mod` modulus) (exponent `div` 2) carry

-- eulers totient for product of 2 primes
phi :: Int -> Int -> Int
phi p q = (p-1) * (q-1)

-- divisibility check
isDivisible :: Int -> Int -> Bool
isDivisible x y 
    | x `mod` y == 0 = True
    | otherwise = False

-- prime check
isPrime :: Int -> Bool 
isPrime x
    | x < 2 = False
    |otherwise = null [y| y <- [2 .. floor (sqrt (fromIntegral x))], isDivisible x y]

-- testing if functions work
main :: IO()
main = do
    print (modExp 3 5 7)
    