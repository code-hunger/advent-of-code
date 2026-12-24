import Data.List (sortBy)
import Data.MultiSet (Occur)
import qualified Data.MultiSet as MultiSet
import Data.Ord (Down (Down), comparing)

input :: IO [Int]
input = map read . lines <$> readFile "01.in"

type Acc a = [(a, Occur)]
top3 list = MultiSet.foldOccur f [] $ MultiSet.fromList list
  where
    f :: a -> Occur -> Acc a -> Acc a
    f x n acc = take 3 $ sortBy (comparing $ Down . snd) $ (x, n) : acc
