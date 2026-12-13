{-# LANGUAGE ImportQualifiedPost #-}
module Day02 (parts, Waypoint(..)) where

import Data.Map.Strict qualified as M


parts = ( (part1, Just "3582")
        , (part2, Just "5695")
        , parseWaypoints
        )


part1 :: [Waypoint] -> String
part1 waypoints = show $ walk Red waypoints
  where
    walk _ [] = 0
    walk loc (x:xs) = distance loc x + walk x xs


part2 :: [Waypoint] -> String
part2 waypoints = show $ maxDistanceFrom Red (countPoints waypoints)
  where
    maxDistanceFrom loc counts
      | 0 == stepsLeft counts = 0
      | otherwise = traveled + maxDistanceFrom next (M.delete next counts)
      where
        traveled = distance loc next + fullDist * pred nextSteps
        (next, nextSteps) = farthest loc
        farthest w = case M.lookup w counts of Nothing -> farthest (prev w)
                                               Just n -> (w, n)

    stepsLeft = M.foldl' (+) 0
    countPoints [] = mempty
    countPoints (x:xs) = M.insertWith (+) x 1 $ countPoints xs


data Waypoint = Red | Orange | Yellow | Green | Blue | Violet
              deriving (Bounded, Enum, Eq, Ord, Show)
fullDist :: Int
fullDist = fromEnum (maxBound :: Waypoint) - fromEnum (minBound :: Waypoint) + 1


-- | The distance between two waypoints.
distance :: (Bounded a, Enum a, Ord a) => a -> a -> Int
distance a b | a < b = fromEnum b - fromEnum a
             | otherwise = fullDist + fromEnum b - fromEnum a


-- | Like pred, but it loops.
prev :: (Bounded a, Enum a, Eq a) => a -> a
prev x
  | x == minBound = maxBound
  | otherwise = pred x


parseWaypoints :: String -> [Waypoint]
parseWaypoints "" = []
parseWaypoints ('\n':xs) = parseWaypoints xs
parseWaypoints (x:xs) = way x : parseWaypoints xs
  where
    way 'r' = Red
    way 'o' = Orange
    way 'y' = Yellow
    way 'g' = Green
    way 'b' = Blue
    way 'v' = Violet
