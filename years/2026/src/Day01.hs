{-# LANGUAGE ImportQualifiedPost #-}
module Day01 (parts) where

import Data.Function (on)
import Data.IntMap.Strict qualified as M
import Data.List (sortBy, sortOn)
import Data.Ord (Down(..))

parts = ( (part1, Just "128108430")
        , (part2, Just "511511116")
        , map read . lines :: String -> [Int]
        )


part1 :: [ID] -> String
part1 input = show $ product (take 3 $ sortIds input (flip compare))


part2 :: [ID] -> String
part2 input = show $ product (take 3 $ sortIds input compare)


type ID = Int


sortIds :: [ID] -> (Int -> Int -> Ordering) -> [ID]
sortIds ids order = sortBy (order `on` (counts M.!)) (M.keys counts)
  where
    counts = countIds ids

    countIds :: [ID] -> M.IntMap ID
    countIds [] = mempty
    countIds (x:xs) = M.insertWith (+) x 1 $ countIds xs
