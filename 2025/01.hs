data Rotation = Up Int | Down Int deriving (Show)

data State = State Int Int deriving (Show)

normalize n =
    let res = n `mod` 100
     in if res < 0 then res + 100 else res

step1 :: State -> Rotation -> State
step1 (State s c) r =
    let res = case r of
            (Up n) -> normalize $ s + normalize n
            (Down n) -> normalize $ s - normalize n
     in State res (if res == 0 then c + 1 else c)

step2 :: State -> Rotation -> State
step2 (State s c) (Up n) =
    let (c', s') = (s + n) `divMod` 100
     in State s' (c + c')
step2 (State 0 c) (Down n) =
    let (q, r) = n `divMod` 100
     in State ((100 - r) `rem` 100) (c + q)
step2 (State s c) (Down n)
    | n < s =
        State (s - n) c
    | otherwise =
        -- more than s turns left. Go to zero and then turn the rest.
        step2 (State 0 (c + 1)) (Down (n - s))

parse :: String -> Rotation
parse ('L' : n) = Down (read @Int n)
parse ('R' : n) = Up (read @Int n)

main = do
    ls <- lines <$> readFile "01.in"
    let solution1 = foldl step1 (State 50 0) $ parse <$> ls
    print solution1
    let solution2 = foldl step2 (State 50 0) $ parse <$> ls
    print solution2
