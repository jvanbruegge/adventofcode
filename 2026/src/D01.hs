module D01 where

import Data.List (sort, sortOn)
import Data.List.NonEmpty (group)
import Data.List.NonEmpty qualified as NE
import Data.Ord (Down (..))
import Text.Read (readMaybe)

solve :: (Ord a) => (Int -> a) -> [Int] -> Int
solve f =
  product
    . fmap snd
    . take 3
    . sortOn (f . fst)
    . fmap (\xs -> (length xs, NE.head xs))
    . group
    . sort

main :: IO ()
main = do
  input <- traverse (readMaybe @Int) . lines <$> readFile "./D01.txt"
  print $ solve Down <$> input
  print $ solve id <$> input
