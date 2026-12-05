module Day03 (main) where

import AoC
import Data.Array.IArray
import Relude
import Relude.Unsafe qualified as Unsafe

main :: IO ()
main = do
  -- testIO 3 $ \t -> do
  --   putTextLn "---"
  --   putTextLn "e:"
  --   putTextLn t
  --   putTextLn ""
  --   putTextLn "r:"
  --   parse t & prettyGrid
  --
  --   parse t & \grid -> cornerToPairs grid (1, 1) & print
  --   parse t & \grid -> cornerToPairs grid (1, 1) & pairsToSquares grid & print
  --   parse t & \grid -> gridToPairs grid & pairsToSquares grid & print

  solve True 3 part1 part2

data Cell = Tree | Ground
  deriving stock (Show)

type Idx = (Nat, Nat)

data Square = MkSquare Idx Idx Idx Idx
  deriving stock (Show)

type Grid = Array Idx Cell

data Pair = MkPair Idx Idx
  deriving stock (Show)

prettyGrid :: Grid -> IO ()
prettyGrid grid = mapM_ (putTextLn . textRepresentation) toSimpleArray
  where
    prettyCell Tree = "T"
    prettyCell Ground = "."
    toSimpleArray = [[grid ! (x, y) | x <- [lowx .. highx]] | y <- [lowy .. highy]]
      where
        ((lowx, lowy), (highx, highy)) = bounds grid

    textRepresentation :: [Cell] -> Text
    textRepresentation = foldl' (\acc y -> acc <> prettyCell y) ""

parse :: Text -> Grid
parse t =
  let
    list2d = lines t & map toString

    toCell '#' = Tree
    toCell '.' = Ground
    toCell _ = error "Input should only be # and ."

    intToNat :: Int -> Nat
    intToNat = fromIntegral >>> integerToNatural >>> fromMaybe (error "This can't be negative")

    getCell x y =
      let char = (list2d Unsafe.!! fromIntegral y) Unsafe.!! fromIntegral x
       in toCell char

    bound = list2d & length & intToNat
   in
    array
      ((1, 1), (bound, bound))
      [((x, y), getCell (x - 1) (y - 1)) | x <- [1 .. bound], y <- [1 .. bound]]

cornerToPairs :: Grid -> (Nat, Nat) -> [Pair]
cornerToPairs grid corner@(corX, corY) =
  let (xMax, _) = snd $ bounds grid
      rowIndices (startX, rowY) = [(x, rowY) | x <- [startX .. xMax]]
      treeToPair cellIdx =
        case grid !? cellIdx of
          Just Tree -> pure $ MkPair corner cellIdx
          _ -> []
   in -- + 1 skips counting the (corner, corner) as a valid pair
      concatMap treeToPair $ rowIndices (corX + 1, corY)

pairsToSquares :: Grid -> [Pair] -> [Square]
pairsToSquares grid = concatMap getSquare
  where
    getSquare (MkPair l@(lX, y) r@(rX, _)) =
      let dist = rX - lX
          (blwLIdx, blwRIdx) = ((lX, y + dist), (rX, y + dist))
          (blwL, blwR) = (grid !? (lX, y + dist), grid !? (rX, y + dist))
       in case (blwL, blwR) of
            (Just Tree, Just Tree) -> [MkSquare l r blwLIdx blwRIdx]
            _ -> mempty

gridToPairs :: Grid -> [Pair]
gridToPairs grid =
  let treeToPairs cellIdx =
        case grid !? cellIdx of
          Just Tree -> [cornerToPairs grid cellIdx]
          _ -> mempty
   in join . join . map treeToPairs $ indices grid

part1 :: Text -> Int
part1 t = parse t & \grid -> gridToPairs grid & pairsToSquares grid & length

part2 :: Text -> Int
part2 _ = 0
