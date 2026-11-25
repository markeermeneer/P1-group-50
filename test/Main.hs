module Main where

import qualified ICalTest.AstTest.Main
import qualified ICalTest.CalendarTest
import qualified ICalTest.DateTimeTest
import qualified ICalTest.FeaturesTest
import ICalTest.Grading
import System.Environment (getArgs)
import System.IO

main :: IO ()
main = do
  hSetEncoding stdout utf8
  args <- getArgs

  -- Check if student name provided as argument
  let studentName = case args of
        [] -> Nothing
        (x:_) -> Just x

  -- Run all tests and generate grade report
  putStrLn "Running B3TC Lab 1 - iCalendar Parser Autotester..."
  putStrLn ""

  -- Run grading tests
  ex1 <- ICalTest.DateTimeTest.testParseDateTime
  ex2 <- ICalTest.DateTimeTest.testRunFunction
  ex3 <- ICalTest.DateTimeTest.testPrintDateTime
  ex4 <- ICalTest.DateTimeTest.testCheckDateTimeValidation
  ex5 <- ICalTest.AstTest.Main.testDataTypes
  ex6 <- ICalTest.CalendarTest.testLexerParser
  ex7 <- ICalTest.CalendarTest.testPrintCalendar
  ex8 <- ICalTest.FeaturesTest.testFeaturesGrading

  putStrLn $ "Done testing, generating report..."

  let allExercises = [ex1, ex2, ex3, ex4, ex5, ex6, ex7, ex8]
  let report = createGradeReport studentName allExercises
  let ereport = generateEmailReport report
  let completionPercent = (100 * totalCp report) `div` totalMaxCp report
  let progressBarLength = 50
  let progressBarCompleted = (completionPercent * progressBarLength) `div` 100
  let progressBarRemaining = progressBarLength - progressBarCompleted
  let progressBar = "["<> replicate progressBarCompleted '#' <> replicate progressBarRemaining '.'
                       <> "] (" <> show completionPercent <> "%)"
  let rfile = "report.txt"

  -- putStrLn report
  writeFile rfile ereport
  putStrLn $ "Report written to file " <> show rfile
  putStrLn $ "Tests passed: " <> progressBar