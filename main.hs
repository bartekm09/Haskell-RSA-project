import System.Random (randomRIO)

-- Computes modulus for large numbers
modExp :: Int -> Int -> Int -> Int
modExp base exponent modulus = helper base exponent 1
    where
        helper _ 0 answer = answer
        helper base exponent carry 
            | exponent `mod` 2 == 1 = helper (base ^ 2 `mod` modulus) (exponent `div` 2) (carry * base `mod` modulus)
            | otherwise = helper (base ^ 2 `mod` modulus) (exponent `div` 2) carry

generatePrime :: Integer -> m Int
generatePrime bits = go
    where
        go = do
            n <- randomRIO (2 ^ (bits-1), 2 ^ bits -1)
            let potential_prime = n 
            if isPrime potential_prime
                then pure potential_prime
                else go

-- Euler's totient for product of 2 primes
phi :: Int -> Int -> Int
phi p q = (p-1) * (q-1)

-- Divisibility check
isDivisible :: Int -> Int -> Bool
isDivisible x y 
    | x `mod` y == 0 = True
    | otherwise = False

-- Prime check
isPrime :: Int -> Bool 
isPrime x
    | x < 2 = False
    |otherwise = null [y| y <- [2 .. floor (sqrt (fromIntegral x))], isDivisible x y]

-- testing if functions work
main :: IO()
main = do
    print (generatePrime 1024)
    