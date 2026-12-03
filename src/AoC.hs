{-# LANGUAGE ImpredicativeTypes #-}

module AoC (solve, test) where

import Control.Exception (try)
import Relude
import System.Directory (doesFileExist)
import Text.Printf (printf)

type Part a = Text -> a

test :: Int -> (Show a) => (Text -> a) -> IO ()
test day f = do
  withInput "example" (printf "inputs/%02d.example.txt" day) $ print . f

examplesForDay :: Int -> (Maybe String, Maybe String)
examplesForDay = \case
  1 -> (ex @Int 186276, ex @Int 193050)
  2 -> (ex @Int 16, Nothing)
  _ -> (Nothing, Nothing)
  where
    ex :: (Show a) => a -> Maybe String
    ex = Just . show

solve :: (Show a, Show b) => Int -> Part a -> Part b -> IO ()
solve day part1 part2 = do
  let (example1, example2) = examplesForDay day
  withInput "example" (printf "inputs/%02d.example.txt" day) $ \input -> do
    check "part 1" (part1 input) example1
    check "part 2" (part2 input) example2
  putStrLn ""
  withInput "input" (printf "inputs/%02d.txt" day) $ \input -> do
    report "part 1" (part1 input)
    report "part 2" (part2 input)

withInput :: String -> FilePath -> (Text -> IO ()) -> IO ()
withInput name path k = do
  exists <- doesFileExist path
  if exists
    then do
      putStrLn (name <> " (" <> path <> ")")
      k . decodeUtf8 =<< readFileBS path
    else putStrLn (name <> ": no " <> path <> " yet")

-- | Print an example answer and whether it matches the expected one.
check :: (Show a) => String -> a -> Maybe String -> IO ()
check label actual expected = do
  result <- evaluate' actual
  putStrLn . (("  " <> label <> ": ") <>) $ case (result, expected) of
    (Left err, _) -> err
    (Right got, Nothing) -> got <> "   (no expected answer set)"
    (Right got, Just want)
      | got == want -> got <> "   OK"
      | otherwise -> got <> "   WRONG, expected " <> want

report :: (Show a) => String -> a -> IO ()
report label actual = do
  result <- evaluate' actual
  putStrLn ("  " <> label <> ": " <> either id id result)

evaluate' :: (Show a) => a -> IO (Either String String)
evaluate' answer = first crashed <$> try (evaluateNF (show answer))
  where
    crashed :: SomeException -> String
    crashed e = "crashed: " <> takeWhile (/= '\n') (displayException e)
