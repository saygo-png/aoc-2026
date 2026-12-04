module Day02 (main) where

import AoC (solve)
import Data.List (elemIndex)
import Data.List.NonEmpty qualified as N
import Data.Map qualified as Map
import Relude
import Relude.Unsafe qualified as Unsafe

main :: IO ()
main = solve False 2 part1 part2

pat, waypoints :: [Char]
pat = "roygbv"
waypoints = cycle pat

parse :: Text -> NonEmpty Char
parse = toString >>> filter (/= '\n') >>> fromList

data Robomemory = MkRobomemory
  { tape :: [Char]
  , distanceTraveled :: Int
  }
  deriving stock (Show)

getDistance :: Char -> Robomemory -> Robomemory
getDistance target MkRobomemory{tape, distanceTraveled} =
  MkRobomemory{tape = drop newIndex tape, distanceTraveled = distanceTraveled + newIndex}
  where
    newIndex = case elemIndex target tape of
      Nothing -> error "target color missing but tape should always contain it"
      -- Happens when going from a color to the same color.
      -- But we have to go to the next one, so we travel the distance of the pattern to end up in the same spot.
      Just 0 -> length pat
      Just i -> i

walk :: NonEmpty Char -> Int
walk program = foldl' (flip getDistance) (MkRobomemory waypoints 0) program & (.distanceTraveled)

part1 :: Text -> Int
part1 = parse >>> walk

--- Part 2

countProgram :: NonEmpty Char -> Map Char Int
countProgram = N.sort >>> N.group >>> map (liftA2 (,) head length) >>> Map.fromList

walkSmart :: Map Char Int -> Int
walkSmart = flip go (MkRobomemory waypoints 0) >>> (.distanceTraveled)
  where
    go :: Map Char Int -> Robomemory -> Robomemory
    go program robomemory
      | null program = robomemory -- When all letters exhausted
      | otherwise =
          let
            ranking = mkRanking robomemory.tape
            isAvailable (color, _) = Map.member color program
            optimalTarget = filter isAvailable ranking & Unsafe.head & fst
            newRobomemory = getDistance optimalTarget robomemory
            adjustedProgram = Map.adjust (subtract 1) optimalTarget program & Map.filter (> 0)
           in
            go adjustedProgram newRobomemory

mkRanking :: [Char] -> [(Char, Robomemory)]
mkRanking tape =
  map (\x -> (x, getDistance x (MkRobomemory tape 0))) pat
    & sortOn (snd >>> (.distanceTraveled) >>> Down)

part2 :: Text -> Int
part2 = parse >>> countProgram >>> walkSmart
