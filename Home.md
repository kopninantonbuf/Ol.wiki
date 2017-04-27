decTo5 :: Integer -> [Integer]
decTo5 n | n <= 4 = [n]
           | otherwise = (decTo5 (n `div` 5)) ++ [n `mod` 5]

palindrom :: Eq a => [a] -> Bool
palindrom []  = True
palindrom [_] = True
palindrom xs  = (head xs) == (last xs) && (palindrom $ init $ tail xs)

primes :: [Integer]
primes = sieve (2 : 3 : possible [1..])
  where
     sieve (p : xs) = p : sieve [x | x <- xs, x `mod` p > 0]
     possible (x : xs) = 6 * x - 1 : 6 * x + 1 : possible xs

isPrime :: Integer -> Bool
isPrime n = shortCircuit || (not $ any divisible $ takeWhile inRangeOf primes)
  where
    shortCircuit = elem n [2,3] || (n < 25 && ((n - 1) `mod` 6 == 0 || (n + 1) `mod` 6 == 0))
    divisible y = n `mod` y == 0
    inRangeOf y = y * y <= n

countPol :: Integer -> Int
countPol n = length $ filter (== True) (s n)
    where s n = map (palindrom . decTo5) $ filter (isPrime) [0..n]
