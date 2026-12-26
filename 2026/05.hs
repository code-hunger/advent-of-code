{-# LANGUAGE LambdaCase #-}

-- import Data.Foldable

import Control.Monad (guard, unless, when)
import Data.Maybe (catMaybes)
import Data.Set (Set, difference, empty, fromList, isSubsetOf, member, singleton, size, toList, union)

data Op = Type6 | Type9 | Oct | Rewrite03 | Rewrite19 | Mul5 | Mul9 | Backspace | Halve deriving (Enum, Bounded, Show)

rewrite :: Int -> Int -> Int -> Int
rewrite n a b
    | n < 10 = if n == a then b else n
    | otherwise = 10 * (rewrite (n `div` 10) a b) + rewrite (n `mod` 10) a b

oct :: Int -> Int
oct n
    | n < 8 = n
    | otherwise = (n `mod` 8) + (oct (n `div` 8)) * 10

apply :: Int -> Op -> Int
apply n = \case
    Type6 -> n * 10 + 6
    Type9 -> n * 10 + 9
    Oct -> oct n
    Rewrite03 -> rewrite n 0 3
    Rewrite19 -> rewrite n 1 9
    Mul5 -> n * 5
    Mul9 -> n * 9
    Backspace -> n `div` 10
    Halve -> n `div` 2

ops :: [Op]
ops = enumFrom Type6

solve1 :: Int
solve1 = sum $ fromList opApplications3
  where
    opApplications3 = [0 `apply` a `apply` b `apply` c | a <- ops, b <- ops, c <- ops]

type ToVisit = Set Int
type Exhausted = Set Int

-- the core of the solution is a state of (toVisit, exhausted) pair,
-- where on each step we exhaust the toVisit set and discover more Ints to visit.
type State = (ToVisit, Exhausted)

step :: State -> State
step (toVisit, exhausted) =
    let reached =
            fromList
                . filter (< 10_000)
                . filter notExhausted
                $ liftA2 apply (toList toVisit) ops
        notExhausted n = not $ n `member` exhausted
        exhausted' = toVisit `union` exhausted
     in (reached `difference` exhausted', exhausted')

main1 :: IO ()
main1 = print solve1

main2 :: IO ()
main2 =
    let (toVisit, exhausted) = until done step (singleton 0, empty)
        done (toVisit, _) = null toVisit
     in do
            putStrLn $ "Numbers under 10^4 not in the set: " ++ show (size $ fromList [0 .. 9999] `difference` exhausted)
            putStrLn $ "Number of elements:\t" ++ show (size exhausted)
            putStrLn $ "Bounds: \t\t" ++ show (minimum exhausted, maximum exhausted)
            putStrLn $ "Sum: \t\t\t" ++ show (sum exhausted)

main :: IO ()
main = main2
