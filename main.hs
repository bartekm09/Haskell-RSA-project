# computes modulus for large numbers
modExp :: Int -> Int -> Int -> Int
modExp base exponent modulus = helper base exponent 1
    where
        helper _ 0 answer = answer
        helper base exponent carry 
            | exponent `mod` 2 == 1 = helper (base ^ 2 `mod` modulus) (exponent `div` 2) (carry * base `mod` modulus)
            | otherwise = helper (base ^ 2 `mod` modulus) (exponent `div` 2) carry

# eulers totient for product of 2 primes
phi :: Int -> Int -> Int
phi p q = (p-1) * (q-1)


# testing if functions work
main :: IO()
main = do
    print (modExp 3 5 7)
    