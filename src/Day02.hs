module Day02 (main) where

import AoC (solve, test)
import Data.List (elemIndex)
import Data.Map qualified as Map
import Debug.Trace (traceIO)
import GHC.Num
import GHC.Show qualified as S
import Relude
import Relude.Unsafe qualified as Unsafe

main :: IO ()
main = solve 2 part1 part2

pat, waypoints :: [Char]
pat = "roygbv"
waypoints = cycle pat

parse :: Text -> [Char]
parse = toString >>> filter (/= '\n')

data Robomemory = MkRobomemory
  { tape :: [Char]
  , currentChar :: Char
  , distanceTraveled :: Int
  }

countProgram :: [Char] -> Map Char Int
countProgram = sort >>> group >>> map (\l -> (Unsafe.head l, length l)) >>> Map.fromList

instance Show Robomemory where
  show rbm = "curr: " <> show rbm.currentChar <> ", tape: " <> show (take 10 rbm.tape) <> ", dst: " <> show rbm.distanceTraveled

getDistance :: Char -> Robomemory -> Robomemory
getDistance target MkRobomemory{tape, currentChar, distanceTraveled} =
  let
    newIndex = case elemIndex target tape & Unsafe.fromJust of
      -- Happens when going from a color to the same color.
      -- But we have to go to the next one, so we travel the distance of the pattern to end up in the same spot.
      0 -> length pat
      i -> i
   in
    MkRobomemory
      { tape = drop newIndex tape
      , currentChar = target
      , distanceTraveled = distanceTraveled + newIndex
      }

walk :: [Char] -> Int
walk program =
  foldl' (flip getDistance) (MkRobomemory waypoints 'r' 0) program
    & (.distanceTraveled)

walkSmart :: Map Char Int -> Int
walkSmart program = go program (MkRobomemory waypoints 'r' 0) & (.distanceTraveled)
  where
    go :: Map Char Int -> Robomemory -> Robomemory
    go program robomemory
      | program == Map.empty = robomemory -- When all letters exhausted
      | otherwise =
          let
            ranking = mkRanking robomemory.currentChar robomemory.tape
            optimalTarget = filter (\x -> (x.currentChar) `elem` Map.keys program) ranking & Unsafe.head & (.currentChar)
            newRobomemory = getDistance optimalTarget robomemory
            adjustedProgram = Map.adjust (\x -> x - 1) optimalTarget program & Map.filter (> 0)
           in
            (go adjustedProgram newRobomemory)

mkRanking :: Char -> [Char] -> [Robomemory]
mkRanking current tape =
  let
    distances = map (\x -> getDistance x (MkRobomemory tape current 0)) pat
    sorted = sortOn ((.distanceTraveled) >>> Down) distances
   in
    take (length pat) sorted

part1, part2 :: Text -> Int
part1 = parse >>> walk
part2 = parse >>> countProgram >>> walkSmart
