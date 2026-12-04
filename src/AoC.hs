{-# LANGUAGE ImpredicativeTypes #-}
{-# LANGUAGE MultilineStrings #-}

module AoC (solve, test, testIO) where

import Control.Exception (try)
import Relude
import System.Directory (doesFileExist)
import Text.Printf (printf)

type Part a = Text -> a

test :: (Show a) => Int -> (Text -> a) -> IO ()
test day f = for_ (examples day) $ \(_, _, input) -> putStrLn "" >> print (f input)

testIO :: Int -> (Text -> IO ()) -> IO ()
testIO day f = for_ (examples day) $ \(_, _, input) -> f input

-- | Examples from the puzzle text: (expected part 1, expected part 2, input).
examples :: Int -> [(Maybe String, Maybe String, Text)]
examples = \case
  1 ->
    [
      ( Just "186276"
      , Just "193050"
      , """
        57
        57
        55
        57
        76
        78
        57
        45
        43
        78
        43
        76
        43
        78
        57
        45
        57
        76
        43
        43
        76
        """
      )
    ]
  2 -> [(Just "16", Nothing, "obbvb")]
  3 ->
    [
      ( Just "1"
      , Nothing
      , """
        #...#
        .....
        .....
        .....
        #...#
        """
      )
    ,
      ( Just "1"
      , Nothing
      , """
        .#..#
        .....
        .....
        .#..#
        .....
        """
      )
    ,
      ( Just "1"
      , Nothing
      , """
        .....
        .....
        .##..
        .##..
        .....
        """
      )
    ,
      ( Just "1"
      , Nothing
      , """
        #.###
        .##.#
        ##.##
        .#.#.
        .##.#
        """
      )
    ,
      ( Just "2"
      , Nothing
      , """
        #..#
        .##.
        .##.
        #..#
        """
      )
    ,
      ( Just "2"
      , Nothing
      , """
        #...#
        .....
        ..#.#
        .....
        #.#.#
        """
      )
    ,
      ( Just "2"
      , Nothing
      , """
        #...#..
        .......
        ..#...#
        .......
        #...#..
        .......
        ..#...#
        """
      )
    ,
      ( Just "2"
      , Nothing
      , """
        .##..
        .##.#
        .....
        #.##.
        ..##.
        """
      )
    ,
      ( Just "5"
      , Nothing
      , """
        #.#.#
        .....
        #.#.#
        .....
        #.#.#
        """
      )
    ,
      ( Just "30"
      , Nothing
      , """
        #####
        #####
        #####
        #####
        #####
        """
      )
    ]
  _ -> []

-- | Check the examples, then print the answers for the real input.
-- An example only runs the parts it has an expected answer for.
-- With showInputs = True, each example's input is printed above its results.
solve :: (Show a, Show b) => Bool -> Int -> Part a -> Part b -> IO ()
solve showInputs day part1 part2 = do
  putStrLn (bold (printf "Day %02d" day) <> dim " - examples")
  results <- forM (zip [1 :: Int ..] (examples day)) $ \(i, (want1, want2, input)) -> do
    let label n = dim (printf "#%-3d" i) <> " part " <> show n
    when showInputs $ do
      putStrLn ("  " <> dim (printf "#%-3d" i) <> " input")
      for_ (lines input) $ \l -> putTextLn (toText (dim "       | ") <> l)
    r1 <- forM (maybeToList want1) (check (label (1 :: Int)) (part1 input))
    r2 <- forM (maybeToList want2) (check (label (2 :: Int)) (part2 input))
    pure (r1 <> r2)
  let passed = length (filter id (concat results))
      total = length (concat results)
      paint = if passed == total then green else red
  if total == 0
    then putStrLn (dim "  no examples yet")
    else putStrLn ("  " <> paint (show passed <> "/" <> show total <> " passed"))
  putStrLn ""
  let path = printf "inputs/%02d.txt" day
  exists <- doesFileExist path
  putStrLn (bold (printf "Day %02d" day) <> dim (" - input (" <> path <> ")"))
  if exists
    then do
      input <- decodeUtf8 <$> readFileBS path
      report "part 1" (part1 input)
      report "part 2" (part2 input)
    else putStrLn (dim "  no input file yet")

-- | Print an example answer and whether it matches the expected one.
check :: (Show a) => String -> a -> String -> IO Bool
check label actual want = do
  result <- evaluate' actual
  let (ok, msg) = case result of
        Left err -> (False, red err <> dim ("  expected " <> want))
        Right got
          | got == want -> (True, green ("OK    " <> got))
          | otherwise -> (False, red ("WRONG " <> got) <> dim ("  expected " <> want))
  putStrLn ("  " <> label <> "  " <> msg)
  pure ok

report :: (Show a) => String -> a -> IO ()
report label actual = do
  result <- evaluate' actual
  putStrLn ("  " <> label <> "  " <> either red bold result)

evaluate' :: (Show a) => a -> IO (Either String String)
evaluate' answer = first crashed <$> try (evaluateNF (show answer))
  where
    crashed :: SomeException -> String
    crashed e = "crashed: " <> takeWhile (/= '\n') (displayException e)

bold, dim, red, green :: String -> String
bold = ansi "1"
dim = ansi "2"
red = ansi "31"
green = ansi "32"

ansi :: String -> String -> String
ansi code str = "\ESC[" <> code <> "m" <> str <> "\ESC[0m"
