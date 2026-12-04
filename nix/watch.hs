import Data.List (intercalate)
import System.Environment (getArgs)
import System.Process (callProcess)
import Text.Printf (printf)
import Text.Read (readMaybe)

main :: IO ()
main = do
  args <- getArgs
  let dayModule = printf "Day%02d" (readDay args)
  callProcess "ghcid" (ghcidArgs dayModule)

readDay :: [String] -> Int
readDay [day] | Just n <- readMaybe day = n
readDay _ = error "give one day number, e.g. watch 5"

ghcidArgs :: String -> [String]
ghcidArgs dayModule =
  [ "--command=cabal repl lib:aoc26 " <> quietRepl
  , "--warnings"
  , "--reload=inputs"
  , "--test=" <> mergedOutput (dayModule <> ".main")
  ]

quietRepl :: String
quietRepl =
  unwords
    [ "--repl-options=-Wno-prepositive-qualified-module"
    , "--repl-options=-Wno-missing-export-lists"
    , "--repl-options=-Wno-name-shadowing"
    ]

-- | Run an IO action with stderr pointed at stdout, both unbuffered, so
-- prints and traces show up in the order they happened. ghcid reads stdout
-- and stderr through separate pipes, which otherwise interleaves them randomly.
-- Both handles are restored afterwards so ghcid still sees ghci's real stderr.
mergedOutput :: String -> String
mergedOutput action =
  intercalate
    " >>= "
    [ "System.IO.hGetBuffering System.IO.stdout"
    , "\\mode -> GHC.IO.Handle.hDuplicate System.IO.stderr"
    , "\\err -> do { GHC.IO.Handle.hDuplicateTo System.IO.stdout System.IO.stderr"
        <> "; System.IO.hSetBuffering System.IO.stdout System.IO.NoBuffering"
        <> "; System.IO.hSetBuffering System.IO.stderr System.IO.NoBuffering"
        <> "; Control.Exception.finally ("
        <> action
        <> ") (GHC.IO.Handle.hDuplicateTo err System.IO.stderr"
        <> " >> System.IO.hSetBuffering System.IO.stdout mode) }"
    ]
