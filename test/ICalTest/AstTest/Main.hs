
-- Screens for code smells in Abstract Syntax Tree type,
-- using metaprogramming.

-- This file contains the control logic.
-- Students shouldn't need to modify this file.

module ICalTest.AstTest.Main where

-- 3rd party libraries
import Control.Exception (SomeException, catch)
import Control.Monad (join)
import Data.Either (partitionEithers)
import Data.Functor ((<&>))
import Data.List (isInfixOf, nub, sort)
import Data.Maybe (isJust, mapMaybe)
import GHC.Generics

-- System under test
import ParseLib.Derived (Parser, eof, parse)
import ICal.Calendar
import ICal.DateTime

-- Other tester modules
import ICalTest.AstTest.Classes
import ICalTest.AstTest.Instances
import ICalTest.Grading
import ICalTest.SafeRun
import ICalTest.Timeout

data TestCalendar = Bastille | BastillePermOne | NewYear
  deriving (Show)

testPath :: TestCalendar -> String
testPath Bastille = "examples/bastille.ics"
testPath BastillePermOne = "examples/bastille-permutation-1.ics"
testPath NewYear = "examples/newyear.ics"

-- | Test result for a single test case
data TestResult = TestResult
  { testName :: String,
    testPassed :: Bool,
    testMessage :: String
  }
  deriving (Show, Eq)

-- | Test Ex 6: Data types
testDataTypes :: IO ExerciseGrade
testDataTypes = do
  putStrLn ""
  putStrLn "Exercise 6: Calendar/Event datatypes"
  -- Check if lexCalendar and parseCalendar work
  canParseCal <-
    catch
      ( do
          content <- readFileWindows "examples/bastille.ics"
          isJust <$> parseCalendarSafe' content
      )
      (\(_ :: SomeException) -> return False)

  if not canParseCal
    then
      return $
        createExerciseGrade
          "6"
          "datatypes"
          10
          [cannotTestDueToDependency "datatypes" ["lexCalendar", "parseCalendar"] 10]
          ["Cannot test: lexCalendar or parseCalendar is not implemented (or timed out after " ++ show timeoutSeconds ++ " seconds)"]
    else do
      let tests = [Bastille, BastillePermOne, NewYear]

      results <- mapM testPrintCalendarFile tests
      let (testResults, reps) = partitionEithers (zipWith (\r t -> (,) t <$> r) results tests)

      let textMatchingIssues = case mapMaybe (uncurry findMatchingTextIssue) reps of
            [] -> []
            (issue : _) -> [issue]
      -- Expected text count
      -- Expected DT count
      -- Expected texts
      -- Expected DTs

      -- -- Check line lengths
      -- lineLengthResults <- mapM checkLineLengths testFiles
      --
      -- let allResults = results ++ lineLengthResults
      --     passCount = length $ filter testPassed allResults
      --     totalCount = length allResults
      --
      --     -- Build detailed feedback
      --     failedTests = filter (not . testPassed) allResults
      --     testDetails =
      --       if null failedTests
      --         then []
      --         else
      --           ["", "Failed print tests:"]
      --             ++ map formatFailedTest (take 5 failedTests)
      --             ++ ( ["  ... and " ++ show (length failedTests - 5) ++ " more" | length failedTests > 5]
      --                )
      --
      --     issues = detectPrintIssues allResults
      --     feedback = ("Passed " ++ show passCount ++ " / " ++ show totalCount ++ " print tests") : testDetails
      --
      let issues = textMatchingIssues
      return $ createExerciseGrade "6" "datatypes" 10 issues [""]

-- | test text counts
-- testTextCount :: TestCalendar -> GenericCalAST -> Bool
-- testTextCount t rep = length (expectedTexts t) == textCount rep
findMatchingTextIssue :: TestCalendar -> GenericCalAST -> Maybe Issue
findMatchingTextIssue t rep =
  if sort actual `elem` (map sort expected)
    then Nothing
    else
      Just $
        Issue
          { deduction = 5,
            title = "Datatype holds unexpected strings.",
            ICalTest.Grading.desc = "Your calendar datatype does not hold correctly formatted text in its fields. Either you have to many data represented as strings, too little, or the strings you store are incorrect.\n" ++ "Expected text contents: " ++ show (sort expected) ++ "\nActual text contents: " ++ show (sort actual)
          }
  where
    expected = expectedTexts t
    actual = textList rep

-- TODO: This should be retreived from reference parser
expectedTexts :: TestCalendar -> [[String]]
expectedTexts BastillePermOne = expectedTexts Bastille
expectedTexts Bastille =
  [
    [ "-//hacksw/handcal//NONSGML v1.0//EN",
      "19970610T172345Z-AF23B2@example.com",
      "Bastille Day Party"
    ],
    [ "2.0",
      "-//hacksw/handcal//NONSGML v1.0//EN",
      "19970610T172345Z-AF23B2@example.com",
      "Bastille Day Party"
    ]
  ]
expectedTexts NewYear =
  [
    [ "www.testMeiCalendar.net",
      "New Years Eve Reminder",
      "Downtown",
      "Let's get together for New Years Eve",
      "ABCD1234",
      "New Years Eve",
      "Another party!!!",
      "ABCD1235",
      "NYE",
      "My place",
      "ABCD1236"
    ],
    [ "2.0",
      "www.testMeiCalendar.net",
      "New Years Eve Reminder",
      "Downtown",
      "Let's get together for New Years Eve",
      "ABCD1234",
      "New Years Eve",
      "Another party!!!",
      "ABCD1235",
      "NYE",
      "My place",
      "ABCD1236"
    ]
  ]

expectedDTs :: TestCalendar -> [DateTime]
expectedDTs = const []

-- | Test parse-print-parse roundtrip
testPrintCalendarFile :: TestCalendar -> IO (Either TestResult GenericCalAST)
testPrintCalendarFile test =
  let path = testPath test
   in do
        catch
          ( do
              content <- readFileWindows path
              parseCalendarSafe' content >>= \case
                Nothing -> return $ Left $ TestResult path False "Did not parse"
                Just cal ->
                  (timeoutEval $ encode cal) <&> \case
                    Nothing -> Left $ TestResult path False "Timed out during printing."
                    Just v -> Right v
          )
          ( \(e :: SomeException) ->
              return $ Left $ TestResult path False ("Exception when inspecting datatype: " ++ show e)
          )

-- ugly hack
readFileWindows :: FilePath -> IO String
readFileWindows p = readFile p >>= return . concatMap (\s -> if s == '\n' then "\r\n" else [s]) . filter (/= '\r')

forceWindowsLineEndings :: String -> String
forceWindowsLineEndings = concatMap (\s -> if s == '\n' then "\r\n" else [s]) . filter (/= '\r')


textList :: GenericCalAST -> [String]
textList = foldCalAST [] valToList (++)
  where
    valToList (CalText t) = [t]
    valToList _ = []

dtList :: GenericCalAST -> [DateTime]
dtList = foldCalAST [] valToList (++)
  where
    valToList (CalDateTime t) = [t]
    valToList _ = []

textCount :: GenericCalAST -> Int
textCount = foldCalAST 0 valToInt (+)
  where
    valToInt (CalText _) = 1
    valToInt _ = 0

dtCount :: GenericCalAST -> Int
dtCount = foldCalAST 0 valToInt (+)
  where
    valToInt (CalDateTime _) = 1
    valToInt _ = 0

-- textCount (AValue (CalText)) = undefined

foldCalAST :: a -> (CalValue -> a) -> (a -> a -> a) -> GenericCalAST -> a
foldCalAST def r comb ast =
  let rec = foldCalAST def r comb
   in case ast of
        (AProduct l r) -> rec l `comb` rec r
        (ASum (Left x)) -> rec x
        (ASum (Right x)) -> rec x
        (ACustom x) -> rec x
        (AValue v) -> r v
        AEmpty -> def
