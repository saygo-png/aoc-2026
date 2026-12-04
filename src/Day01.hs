module Day01 (main) where

import AoC (solve)
import Data.Text.Read qualified as T
import Relude
import Relude.Unsafe qualified as Unsafe

main :: IO ()
main = solve False 1 part1 part2

parse :: Text -> [Int]
parse t = lines t & map (T.decimal @Int >>> fromRight (error "not a number") >>> fst)

part1 :: Text -> Int
part1 =
  parse
    >>> (sort >>> group)
    >>> sortOn (length >>> Down)
    >>> take 3
    >>> map Unsafe.head
    >>> product

part2 :: Text -> Int
part2 =
  parse
    >>> (sort >>> group)
    >>> sortOn length
    >>> take 3
    >>> map Unsafe.head
    >>> product
