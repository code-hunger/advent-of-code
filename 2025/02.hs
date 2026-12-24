parse :: String -> [(String, String)]
parse [] = []
parse (',' : str) = parse str
parse str =
    let (interval, rest) = break (== ',') str
        (a, '-' : b) = break (== '-') interval
     in (a, b) : parse rest

nextInvalid :: String -> Int
nextInvalid s
    | even n =
        read prefix
            + if suffix `exceeds` prefix
                then 1
                else 0
    | otherwise = 10 ^ halfN
  where
    prefix = take halfN s
    suffix = drop halfN s
    halfN = n `div` 2
    n = length s

prevInvalid :: String -> Int
prevInvalid [] = error "empty string"
prevInvalid [_] = 0
prevInvalid s
    | even n =
        read prefix
            + if prefix `exceeds` suffix
                then -1
                else 0
    | otherwise = 10 ^ halfN - 1
  where
    prefix = take halfN s
    suffix = drop halfN s
    halfN = n `div` 2
    n = length s

exceeds :: String -> String -> Bool
exceeds [] [] = False
(a : as) `exceeds` (b : bs) = a > b || (a == b && as `exceeds` bs)
exceeds _ _ = error "exceeds: cannot compare strings of different length"

count from to = prevInvalid to - nextInvalid from + 1

invalidSum from to = 0 `max` sumRangeIncl (double $ nextInvalid from, double $ prevInvalid to)
  where
    sumRangeIncl (n, m) = (m - n) * (m + n + 1)
    double n = read @Int $ show n ++ show n

main :: IO ()
main = do
    intervals <- parse . mconcat . lines <$> readFile "02.in"
    let
        f (from, to) = (nextInvalid from, prevInvalid to, invalidSum from to)
    -- f = uncurry count
    mapM_ print $ f <$> intervals
    putStrLn "Total:"
    print $ sum $ uncurry invalidSum <$> intervals
