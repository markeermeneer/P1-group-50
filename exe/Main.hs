-- You can use this file to test your functions: `cabal run` executes main.
-- For example, if main is set to mainDateTime or mainCalendar:
-- echo "19970610T172345Z" | cabal run
-- cat examples/bastille.ics | cabal run
-- Feel free to use ghci instead, or to change functions here to test whatever you want.

-- There is also a fully automated test suite can run with `cabal test`.
-- We recommend testing manually (i.e. with this file) first,
-- to avoid over-fitting your solution to the test cases in the `cabal test` suite.

module Main where

import ICal.DateTime
import ICal.Calendar
import ICal.Features
import System.Environment
import System.IO


data Result = SyntaxError | Invalid DateTime | Valid DateTime deriving (Eq, Ord)

prettyShow :: Result -> String
prettyShow SyntaxError = "date/time with wrong syntax"
prettyShow (Invalid _) = "good syntax, but invalid date or time values"
prettyShow (Valid x)   = "valid date: " ++ printDateTime x

main :: IO ()
main = do
  disableNewlineTranslations
  mainDateTime  -- Invert comments to test other parser
  -- mainCalendar

mainDateTime :: IO ()
mainDateTime = interact (printOutput . processCheck . processInput)
  where
    processInput = map (run parseDateTime) . lines
    processCheck = map (maybe SyntaxError (\x -> if checkDateTime x then Valid x else Invalid x))
    printOutput  = unlines . map prettyShow

mainCalendar :: IO ()
mainCalendar = interact (show . parseCalendar')

readCalendar :: FilePath -> IO (Maybe Calendar)
readCalendar path = do
  string <- readFileWindows path
  return $ parseCalendar' string

-- These three functions fight Haskell's newline translation:
-- without them, on Windows machines, "\r\n" will be read as "\n"
-- and "\n" will be written as "\r\n".
--
-- Haskell's newline translation interferes with
-- the iCal format's hard requirement that
-- newlines in an iCal file are always encoded as "\r\n",
-- regardless of operating system.
disableNewlineTranslations :: IO ()
disableNewlineTranslations = do
  hSetNewlineMode stdin  noNewlineTranslation
  hSetNewlineMode stdout noNewlineTranslation
readFileWindows :: FilePath -> IO String
readFileWindows p = withBinaryFile p ReadMode hGetContents
writeFileWindows :: FilePath -> String -> IO ()
writeFileWindows p s = withBinaryFile p WriteMode (`hPutStr` s)
