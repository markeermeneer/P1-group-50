
module ICalTest.FeaturesTest where

-- 3rd party libraries
import Control.Exception (SomeException, catch, evaluate)
import Data.List (isInfixOf, nub)
import System.IO

-- System under test
import ICal.Calendar (Calendar)
import ICal.DateTime
  ( Date (Date),
    DateTime (DateTime),
    Day (Day),
    Hour (Hour),
    Minute (Minute),
    Month (Month),
    Second (Second),
    Time (Time),
    Year (Year),
    parseDateTime
  )
import ICal.Features
  ( checkOverlapping,
    countEvents,
    findEvents,
    timeSpent,
  )

-- Other tester modules
import ICalTest.SafeRun (parseCalendarSafe', safeRun)
import ICalTest.Grading

-- Import these from CalendarTest but define safeReadCalendar locally
readFileWindows :: FilePath -> IO String
readFileWindows p = readFile p >>= return . concatMap (\s -> if s == '\n' then "\r\n" else [s]) . filter (/= '\r')

-- Safe version that catches all exceptions
safeReadCalendar :: FilePath -> IO (Maybe Calendar)
safeReadCalendar path =
  catch
    ( do
        content <- readFileWindows path
        catch
          (parseCalendarSafe' content)
          (\(_ :: SomeException) -> return Nothing)
    )
    (\(_ :: SomeException) -> return Nothing)

safeParseDateTime :: String -> IO (Maybe DateTime)
safeParseDateTime s = catch
    (safeRun parseDateTime s) 
    (\(_ :: SomeException) -> return Nothing)

-- | Test result for a single test case
data TestResult = TestResult
  { testName :: String,
    testPassed :: Bool,
    testMessage :: String
  }
  deriving (Show, Eq)

-- | Test Ex 9: Features
testFeaturesGrading :: IO ExerciseGrade
testFeaturesGrading = do
  putStrLn ""
  putStrLn "Testing Exercise 9: Calendar analysis functions..."

  -- Try to parse calendars with full exception safety
  maybeRooster <- safeReadCalendar "examples/rooster_infotc.ics"
  maybeBastille <- safeReadCalendar "examples/bastille.ics"

  -- Also parse misc. test date (e.g. specific times) safely, using students' parsers
  mdt1 <- safeParseDateTime "19970714T170000"
  mdt2 <- safeParseDateTime "19970715T040000"
  mdt3 <- safeParseDateTime "20121119T142000"

  case (maybeRooster, maybeBastille, mdt1, mdt2, mdt3) of
    (Just rooster, Just bastille, Just dt1, Just dt2, Just dt3) -> do
      -- Both parsed successfully, run full tests
      results <-
        mapM
          runTestSafe
          [ ("countEvents", testCountEvents bastille 1 "bastille.ics"),
            ("countEvents", testCountEvents rooster 56 "rooster_infotc.ics"),
            ("findEvents", testFindEvents bastille dt1 1 "Start time of event should be included"),
            ("findEvents", testFindEvents bastille dt2 0 "End time of event should be excluded"),
            ("findEvents", testFindEvents rooster dt3  2 "2 overlapping events"),
            ("checkOverlapping", testCheckOverlapping bastille False "bastille.ics"),
            ("checkOverlapping", testCheckOverlapping rooster True "rooster_infotc.ics"),
            ("timeSpent", testTimeSpent bastille "Bastille Day Party" 660 "Single occurence of summary"),
            ("timeSpent", testTimeSpent rooster "PRACT INFOB3TC group: 2" 945 "Repeated occurence of summary"),
            ("timeSpent", testTimeSpent rooster "PRACT INFOB3TC group: 100" 0 "No occurence of summary")
          ]

      let passCount = length $ filter testPassed results
          totalCount = length results

          failedTests = filter (not . testPassed) results
          testDetails =
            if null failedTests
              then []
              else
                ["", "Failed feature tests:"]
                  ++ map formatFailedTest failedTests

          issues = detectFeatureIssues results
          feedback = ("Passed " ++ show passCount ++ " / " ++ show totalCount ++ " feature tests") : testDetails

      return $ createExerciseGrade "9" "Calendar features" 24 issues feedback
    _ -> do
      -- Parser failed, but we can still test the functions with simple data
      -- putStrLn "Note: Calendar parsing failed, testing functions with simple test data..."
      return $
        createExerciseGrade
          "9"
          "Calendar features"
          24
          [cannotTestDueToDependency "Calendar features" ["lexCalendar", "parseCalendar"] 24]
          ["Cannot test calendar features because calendar parsing is not working.", "Please ensure your lexCalendar, parseCalendar, parseDateTime, and run functions are correct."]

-- Helper to run a test safely and catch exceptions
runTestSafe :: (String, TestResult) -> IO TestResult
runTestSafe (funcName, testResult) =
  catch
    ( do
        -- Force evaluation of the test result and all its fields
        let name = testName testResult
            passed = testPassed testResult
            msg = testMessage testResult
        evaluate passed -- This will trigger any undefined
        evaluate (length name) -- Force name evaluation
        evaluate (length msg) -- Force message evaluation
        return testResult
    )
    ( \(e :: SomeException) -> do
        let msg = show e
            safeName = catch (evaluate (testName testResult)) (\(_ :: SomeException) -> return funcName)
        name <- safeName
        return $
          TestResult
            name
            False
            ( if "undefined" `isInfixOf` msg
                then funcName ++ " not implemented (undefined)"
                else "Exception: " ++ msg
            )
    )

-- Format a failed test for display
formatFailedTest :: TestResult -> String
formatFailedTest t =
  "  Failed | "
    ++ testName t
    ++ (if null (testMessage t) then "" else " - " ++ testMessage t)

-- | Test countEvents
testCountEvents :: Calendar -> Int -> String -> TestResult
testCountEvents cal expected desc =
  let result = countEvents cal
   in TestResult
        ("countEvents - " ++ desc)
        (result == expected)
        ("Expected " ++ show expected ++ ", got " ++ show result)

-- | Test findEvents
testFindEvents :: Calendar -> DateTime -> Int -> String -> TestResult
testFindEvents cal dt expected desc =
  let result = findEvents dt cal
   in TestResult
        ("findEvents - " ++ desc)
        True
        ("This test is disabled for the 2025/2026 academic year, " ++
        "because we shipped a buggy autograder some students 'corrected' their submissions to match it")

-- | Test checkOverlapping
testCheckOverlapping :: Calendar -> Bool -> String -> TestResult
testCheckOverlapping cal expected desc =
  let result = checkOverlapping cal
   in TestResult
        ("checkOverlapping - " ++ desc)
        (result == expected)
        ("Expected " ++ show expected ++ ", got " ++ show result)

-- | Test timeSpent
testTimeSpent :: Calendar -> String -> Int -> String -> TestResult
testTimeSpent cal summ expected desc =
  let result = timeSpent summ cal
   in TestResult
        ("timeSpent - " ++ desc)
        (result == expected)
        ("Expected " ++ show expected ++ ", got " ++ show result)

-- | Detect feature issues and calculate appropriate deductions
detectFeatureIssues :: [TestResult] -> [Issue]
detectFeatureIssues results =
  let failedTests = filter (not . testPassed) results

      -- Group failed tests by function name
      groupByFunction =
        foldr
          ( \t acc ->
              let funcName = extractFunctionName (testName t)
                  isUndefined = "not implemented" `isInfixOf` testMessage t
               in ((funcName, isUndefined, t) : acc)
          )
          []
          failedTests

      -- Get unique function names that failed
      failedFunctions = nub $ map (\(f, _, _) -> f) groupByFunction

      -- Calculate issues per function
      functionIssues = map (calculateFunctionIssue groupByFunction) failedFunctions
   in functionIssues
  where
    -- Extract function name from test name (e.g., "countEvents - bastille.ics" -> "countEvents")
    extractFunctionName name = takeWhile (/= ' ') name

    -- Calculate issue for a specific function
    calculateFunctionIssue :: [(String, Bool, TestResult)] -> String -> Issue
    calculateFunctionIssue groupedTests funcName =
      let testsForFunc = filter (\(f, _, _) -> f == funcName) groupedTests
          hasUndefined = any (\(_, u, _) -> u) testsForFunc
          failedCount = length testsForFunc
          -- Each function has 2-3 tests, worth 6 cp total (24 / 4 functions)
          -- Deduct proportionally based on failed tests
          deductionPerFunction = 6
          deductionPerTest = if funcName == "findEvents" || funcName == "timeSpent" then 2 else 3
          actualDeduction = min deductionPerFunction (fromIntegral failedCount * deductionPerTest)
       in if hasUndefined
            then functionNotImplemented actualDeduction funcName
            else functionIncorrect actualDeduction funcName