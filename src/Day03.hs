module Day03 (main) where

import AoC (solve)
import Relude

main :: IO ()
main = solve False 3 part1 part2

data Cell = Tree | Ground

data Square = Nat Nat Nat Nat

part1 :: Text -> Int
part1 _ = 0

part2 :: Text -> Int
part2 _ = 0
