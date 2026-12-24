{-# LANGUAGE DuplicateRecordFields #-}

import Data.Foldable (foldl')
import Data.MultiSet (Occur)
import qualified Data.MultiSet as MultiSet

data State1 = State1
    { letter :: Int
    , travelled :: Int
    }
    deriving (Show)

(State1 l travelled) `step` n =
    State1
        { letter = n
        , travelled =
            travelled
                + if n > l
                    then n - l
                    else 6 - l + n
        }

part1 :: String -> State1
part1 = foldl' step' (State1 0 0)
  where
    s `step'` n = s `step` toInt n
    toInt 'r' = 0
    toInt 'o' = 1
    toInt 'y' = 2
    toInt 'g' = 3
    toInt 'b' = 4
    toInt 'v' = 5

main1 = readFile "02.in" >>= print . part1 . head . lines

main2 = readFile "02.in" >>= print . part2 . MultiSet.fromList . head . lines
  where
    -- my input has no 'g' so we look only at the other cases
    part2 s =
        let r = MultiSet.occur 'r' s
            o = MultiSet.occur 'o' s
            y = MultiSet.occur 'y' s
            b = MultiSet.occur 'b' s
            v = MultiSet.occur 'v' s
         in r * 6 -- doing the 'r's
                + 5 -- go to the first 'v'
                + (v - 1) * 6 -- do the 'v's
                + 5 -- go from V to B in ROYGBV
                + (b - 1) * 6
                + 4 -- go from B to Y
                + (y - 1) * 6
                + 5
                + (o - 1) * 6
