
module ICalTest.DateTimeTest where

-- 3rd party libraries
import Control.Applicative ((<|>))
import Control.Exception (SomeException, catch, evaluate)
import Data.List (isInfixOf, nub)
import Data.Maybe (isNothing)
import Data.Time (isLeapYear)

-- System under test
import ParseLib.Derived (Parser, eof, parse, symbol, (*>), (<$), (<*), (<<|>))
import ICal.DateTime
  ( Date (..),
    DateTime (..),
    Day (Day, runDay),
    Hour (Hour, runHour),
    Minute (Minute, runMinute),
    Month (Month, runMonth),
    Second (Second, runSecond),
    Time (..),
    Year (Year, runYear),
    checkDateTime,
    parseDateTime,
    printDateTime,
    run,
  )

-- Other tester modules
import ICalTest.DateTimeSafe (parseDateTimeSafe, printDateTimeSafe, runSafe)
import ICalTest.Grading

-- | Test result for a single test case
data TestResult = TestResult
  { testName :: String,
    testPassed :: Bool,
    testMessage :: String
  }
  deriving (Show, Eq)

-- | Test Ex 1: parseDateTime
testParseDateTime :: IO ExerciseGrade
testParseDateTime = do
  putStrLn ""
  putStrLn "Testing Exercise 1: parseDateTime..."

  let validTests =
        [ ("20120229T112600", "Valid leap year date"),
          ("20120229T112600Z", "Valid leap year date with UTC"),
          ("19970610T172345Z", "Valid date with UTC marker"),
          ("20101231T230000", "Valid end of year date"),
          ("20111012T083945", "Valid date without UTC")
        ]

  let invalidTests =
        [ ("2101231T230000", "Too few digits in year (should be 4)"),
          ("199706190T172345Z", "Too many digits in date part (9 instead of 8)"),
          ("20101931230000", "Missing 'T' separator"),
          ("20100229T1126600", "Too many digits in seconds (7 instead of 6)"),
          ("19970610T1723951Z", "Too many digits in seconds (7 instead of 6)"),
          ("19970715T40000Z", "Missing digit in time (5 instead of 6)"),
          ("abc", "Non-numeric input"),
          ("", "Empty string"),
          ("19970610L172345Z", "Wrong separator 'L' instead of 'T'"),
          ("19970610X172345Z", "Wrong separator 'X' instead of 'T'"),
          ("19970610t172345Z", "Lowercase 't' instead of uppercase 'T'"),
          ("19970610T172345X", "Invalid trailing character 'X'"),
          ("19970610T172345Zabc", "Valid datetime with garbage after"),
          ("19970610T172345ZZ", "Multiple Z markers"),
          (" 19970610T172345Z", "Leading whitespace"),
          ("19970610T172345Z ", "Trailing whitespace"),
          ("19970610 T172345Z", "Space before T separator")
        ]

  -- Test valid inputs
  validResults <- mapM (testParseDateTimeCase True) validTests
  invalidResults <- mapM (testParseDateTimeCase False) invalidTests

  let allResults = validResults ++ invalidResults
      passCount = length $ filter testPassed allResults
      totalCount = length allResults

      -- Build detailed feedback with test results
      failedTests = filter (not . testPassed) allResults
      testDetails =
        if null failedTests
          then []
          else
            ["", "Failed tests:"]
              ++ map formatFailedTest failedTests

  -- Detect issues
  let issues = detectParseIssues allResults
      feedback = ("Passed " ++ show passCount ++ " / " ++ show totalCount ++ " tests") : testDetails

  return $ createExerciseGrade "1" "parseDateTime" 16 issues feedback

-- | Test Ex 2: run function
testRunFunction :: IO ExerciseGrade
testRunFunction = do
  putStrLn ""
  putStrLn "Testing Exercise 2: run function..."

  results <-
    mapM
      runTestSafe
      [ testRunBasic,
        testRunComplete,
        testRunAlternatives
      ]

  let passCount = length $ filter testPassed results
      totalCount = length results
      failedTests = filter (not . testPassed) results
      testDetails =
        if null failedTests
          then []
          else
            ["", "Failed tests:"]
              ++ map formatFailedTest failedTests

  let issues = detectRunIssues results
      feedback = ("Passed " ++ show passCount ++ " / " ++ show totalCount ++ " tests") : testDetails

  return $ createExerciseGrade "2" "run" 6 issues feedback

-- Safe test runners for run function tests
testRunBasic :: IO TestResult
testRunBasic =
  catch
    ( do
        let p = symbol 'a' :: Parser Char Char
        result <- evaluate (run p "a")
        return $ TestResult "run (symbol 'a') \"a\" == Just 'a'" (Just 'a' == result) ""
    )
    (\(e :: SomeException) -> return $ TestResult "run (symbol 'a') \"a\" == Just 'a'" False ("Exception: " ++ show e))

testRunComplete :: IO TestResult
testRunComplete =
  catch
    ( do
        let p = symbol 'a' :: Parser Char Char
        result <- evaluate (run p "aa")
        return $
          TestResult
            "run p \"aa\" == Nothing"
            (isNothing result)
            "Your runner should only parse complete inputs. Perhaps you forgot to include eof?"
    )
    (\(e :: SomeException) -> return $ TestResult "run p \"aa\" == Nothing" False ("Exception: " ++ show e))

testRunAlternatives :: IO TestResult
testRunAlternatives =
  catch
    ( do
        let p = symbol 'a' :: Parser Char Char
        result <- evaluate (run (True <$ p <|> False <$ p) "a")
        return $ TestResult "run with alternatives" (Just True == result) "Expected Just True (first alternative), got something else"
    )
    (\(e :: SomeException) -> return $ TestResult "run with alternatives" False ("Exception: " ++ show e))

-- Helper to run IO test safely
runTestSafe :: IO TestResult -> IO TestResult
runTestSafe test = catch test (\(e :: SomeException) -> return $ TestResult "test" False ("Exception: " ++ show e))

-- | Test Ex 3: printDateTime (via roundtrip)
testPrintDateTime :: IO ExerciseGrade
testPrintDateTime = do
  putStrLn ""
  putStrLn "Testing Exercise 3: printDateTime..."

  let validTests =
        [ ("20120229T112600", "Valid leap year date"),
          ("20120229T112600Z", "Valid leap year date with UTC"),
          ("19970610T172345Z", "Valid date with UTC marker"),
          ("20101231T230000", "Valid end of year date"),
          ("20111012T083945", "Valid date without UTC")
        ]

  validResults <- mapM testPrintDateTimeCase validTests

  let allResults = validResults
      passCount = length $ filter testPassed allResults
      totalCount = length allResults
      failedTests = filter (not . testPassed) allResults
      testDetails =
        if null failedTests
          then []
          else
            ["", "Failed tests:"]
              ++ map formatFailedTest failedTests

  let issues = detectPrintIssues allResults
      feedback = ("Passed " ++ show passCount ++ " / " ++ show totalCount ++ " tests") : testDetails

  return $ createExerciseGrade "3" "printDateTime" 6 issues feedback

-- Format a failed test for display
formatFailedTest :: TestResult -> String
formatFailedTest t =
  "  Failed: "
    ++ testName t
    ++ (if null (testMessage t) then "" else "\n    -> " ++ testMessage t)

-- | Test a single parseDateTime case
testParseDateTimeCase :: Bool -> (String, String) -> IO TestResult
testParseDateTimeCase shouldSucceed (input, description) = do
  catch
    ( do
        result <- evaluate (runSafe parseDateTime input)
        case result of
          Nothing ->
            if shouldSucceed
              then return $ TestResult ("input: " ++ input ++ " " ++ description) False "Should parse but returned Nothing"
              else return $ TestResult ("input: " ++ input ++ " " ++ description) True "Correctly rejected invalid input"
          Just dt -> do
            -- Force evaluation of the DateTime to catch any undefined in its construction
            -- Also check if the parsed values make sense
            let y = runYear (year (date dt))
                m = runMonth (month (date dt))
                d = runDay (day (date dt))
                h = runHour (hour (time dt))
                min = runMinute (minute (time dt))
                s = runSecond (second (time dt))
                u = ICal.DateTime.utc dt
            evaluate (y + m + d + h + min + s) -- Force evaluation
            if shouldSucceed
              then return $ TestResult ("Input: " ++ input ++ ". " ++ description) True "Parsed successfully"
              else return $ TestResult ("Input: " ++ input ++ ". " ++ description) False ("Should reject but parsed")
    )
    ( \(e :: SomeException) ->
        return $ TestResult description False ("Exception: " ++ show e)
    )

-- | Test printDateTime via roundtrip
testPrintDateTimeCase :: (String, String) -> IO TestResult
testPrintDateTimeCase (input, description) = do
  catch
    ( do
        result <- evaluate (runSafe parseDateTime input)
        case result of
          Nothing -> return $ TestResult description False "Couldn't parse input"
          Just dt -> do
            printed <- evaluate (printDateTime dt)
            if printed == input
              then return $ TestResult description True "Parse-print roundtrip OK"
              else return $ TestResult description False ("Printed as '" ++ printed ++ "' instead of '" ++ input ++ "'")
    )
    ( \(e :: SomeException) ->
        return $ TestResult description False ("Exception: " ++ show e)
    )

-- | Detect parse issues from test results
detectParseIssues :: [TestResult] -> [Issue]
detectParseIssues results =
  let failedTests = filter (not . testPassed) results
      passedTests = filter testPassed results

      -- Count different types of failures
      validInputFailures = filter (\t -> "Valid" `isInfixOf` testName t && not (testPassed t)) results
      invalidInputFailures = filter (\t -> not ("Valid" `isInfixOf` testName t) && not (testPassed t)) results

      -- Check for parsing but with wrong values
      hasParseValueError =
        any (\t -> "Parsed but values incorrect" `isInfixOf` testMessage t) failedTests

      -- Check if parser accepted "too many digits" inputs
      extraDigitsFailures = filter (\t -> "Too many digits" `isInfixOf` testName t && "Should reject but parsed" `isInfixOf` testMessage t) failedTests
      acceptedExtraDigits = length extraDigitsFailures >= 2

      -- Check for separator issues
      acceptedWrongSeparator =
        any
          ( \t ->
              ("Wrong separator" `isInfixOf` testName t || "Lowercase 't'" `isInfixOf` testName t)
                && "Should reject but parsed" `isInfixOf` testMessage t
          )
          failedTests

      -- Check for missing separator
      acceptedNoSeparator =
        any (\t -> "Missing 'T' separator" `isInfixOf` testName t && "Should reject but parsed" `isInfixOf` testMessage t) failedTests

      -- Check for OTHER invalid format failures (excluding the specific ones above)
      acceptedOtherInvalidFormat =
        any
          ( \t ->
              ("Should reject but parsed" `isInfixOf` testMessage t)
                && not ("Too many digits" `isInfixOf` testName t)
                && not ("Wrong separator" `isInfixOf` testName t)
                && not ("Lowercase 't'" `isInfixOf` testName t)
                && not ("Missing 'T' separator" `isInfixOf` testName t)
          )
          failedTests

      hasUndefined =
        any
          ( \t ->
              "undefined" `isInfixOf` testMessage t
                || "Prelude.undefined" `isInfixOf` testMessage t
                || "Exception" `isInfixOf` testMessage t
          )
          failedTests

      hasParseReturnedNothing =
        any (\t -> "Should parse but returned Nothing" `isInfixOf` testMessage t) failedTests

      -- Check if ALL valid inputs failed with "returned Nothing"
      allValidInputsReturnedNothing =
        let validTests = filter (\t -> "Valid" `isInfixOf` testName t) results
         in not (null validTests) && all (\t -> not (testPassed t) && "Should parse but returned Nothing" `isInfixOf` testMessage t) validTests

      allFailed = not (null failedTests) && length failedTests == length results

      -- Only use parserUsesInteger if ONLY "too many digits" failures exist
      onlyExtraDigitsFailures = acceptedExtraDigits && not acceptedOtherInvalidFormat

      -- Identify specific issues
      specificIssues =
        ([parserUsesInteger | onlyExtraDigitsFailures])
          ++ ([parserAcceptsWrongSeparator | acceptedWrongSeparator])
          ++ ([parserMissingTSeparator | acceptedNoSeparator])
          -- ++ ([parserAcceptsInvalidFormat | acceptedOtherInvalidFormat])
          ++ ([parserRejectsValidInput | hasParseReturnedNothing])
          ++ ([parserParsesIncorrectValues | hasParseValueError])

      -- Per-test issues ONLY for failures NOT already covered by specific issues
      perTestIssues =
        if null specificIssues
          then map createIssueForFailure failedTests
          else map createIssueForFailure (filter (not . coveredBySpecificIssue) failedTests)

      completelyBroken = hasUndefined || allFailed || allValidInputsReturnedNothing
   in nub $
        if completelyBroken
          then [functionNotImplemented 16 "parseDateTime"]
          else specificIssues ++ perTestIssues
  where
    -- Check if a failure is already covered by a specific issue
    coveredBySpecificIssue :: TestResult -> Bool
    coveredBySpecificIssue test =
      let msg = testMessage test
          name = testName test
       in ("Too many digits" `isInfixOf` name && "Should reject but parsed" `isInfixOf` msg)
            || (("Wrong separator" `isInfixOf` name || "Lowercase 't'" `isInfixOf` name) && "Should reject but parsed" `isInfixOf` msg)
            || ("Missing 'T' separator" `isInfixOf` name && "Should reject but parsed" `isInfixOf` msg)
            || ( "Should reject but parsed" `isInfixOf` msg
                   && not ("Too many digits" `isInfixOf` name)
                   && not ("Wrong separator" `isInfixOf` name)
                   && not ("Lowercase 't'" `isInfixOf` name)
                   && not ("Missing 'T' separator" `isInfixOf` name)
               )
            || ("Should parse but returned Nothing" `isInfixOf` msg)
            || ("Parsed but values incorrect" `isInfixOf` msg)

    createIssueForFailure :: TestResult -> Issue
    createIssueForFailure test =
      let (deduct, issueTitle) = categorizeFailure test
       in functionIncorrectWithMessage
            deduct
            "parseDateTime"
            (testName test ++ (if null (testMessage test) then "" else ": " ++ testMessage test))

    categorizeFailure :: TestResult -> (Int, String)
    categorizeFailure test
      | "Too many digits" `isInfixOf` testName test && "Should reject but parsed" `isInfixOf` testMessage test =
          (2, "Accepts input with too many digits")
      | ("Wrong separator" `isInfixOf` testName test || "Lowercase 't'" `isInfixOf` testName test) && "Should reject but parsed" `isInfixOf` testMessage test =
          (2, "Accepts wrong separator")
      | "Missing 'T' separator" `isInfixOf` testName test && "Should reject but parsed" `isInfixOf` testMessage test =
          (2, "Doesn't enforce 'T' separator")
      | "Should reject but parsed" `isInfixOf` testMessage test =
          (2, "Accepts malformed input")
      | "Should parse but returned Nothing" `isInfixOf` testMessage test =
          (2, "Rejects valid input")
      | "Parsed but values incorrect" `isInfixOf` testMessage test =
          (2, "Produces incorrect values")
      | otherwise =
          (2, "Test failure")

-- Helper to check if a failure matches a specific issue
matchesSpecificIssue :: [Issue] -> TestResult -> Bool
matchesSpecificIssue issues test =
  let msg = testMessage test
      name = testName test
   in any (\i -> matchesIssue i name msg) issues
  where
    matchesIssue i name msg
      | title i == "Possible: Parser may use 'integer' instead of '(new)digit'" =
          "Too many digits" `isInfixOf` name
      | title i == "Parser accepts wrong separators" =
          "Wrong separator" `isInfixOf` name || "Lowercase 't'" `isInfixOf` name
      | title i == "Parser doesn't enforce 'T' separator" =
          "Missing 'T' separator" `isInfixOf` name
      | title i == "Parser accepts some malformed inputs" =
          "Should reject but parsed" `isInfixOf` msg
            && not ("Too many digits" `isInfixOf` name)
            && not ("Wrong separator" `isInfixOf` name)
            && not ("Lowercase 't'" `isInfixOf` name)
            && not ("Missing 'T' separator" `isInfixOf` name)
      | title i == "Parser rejects some valid inputs" =
          "Should parse but returned Nothing" `isInfixOf` msg
      | title i == "Parser produces incorrect values on valid inputs" =
          "Parsed but values incorrect" `isInfixOf` msg
      | otherwise = False

-- | Detect run issues from test results
detectRunIssues :: [TestResult] -> [Issue]
detectRunIssues results =
  let failedTests = filter (not . testPassed) results
      hasRunnerEofFail =
        any
          (\t -> "Your runner should only parse complete inputs" `isInfixOf` testMessage t)
          failedTests
      hasUndefined =
        any
          ( \t ->
              "undefined" `isInfixOf` testMessage t
                || "Exception" `isInfixOf` testMessage t
          )
          failedTests
      hasBasicFailure =
        any (\t -> "run (symbol 'a') \"a\" == Just 'a'" == testName t && not (testPassed t)) results
      hasAlternativeFailure =
        any (\t -> "run with alternatives" == testName t && not (testPassed t)) results

      allFailed = not (null failedTests) && length failedTests == length results

      specificIssues
        | hasUndefined || allFailed = [functionNotImplemented 6 "run"]
        | hasBasicFailure = [basicRunnerFailure]
        | otherwise = [runnerMissingEof | hasRunnerEofFail] ++ [alternativesFailure | hasAlternativeFailure]

      -- Catch-all for remaining failures (round up per 1 failure = 1 pt)
      uncoveredFailures =
        length failedTests
          - length
            ( filter
                ( \t ->
                    hasRunnerEofFail || hasBasicFailure || hasAlternativeFailure
                )
                failedTests
            )

      catchAllDeduction =
        let remainingCp = 6 - sum (map deduction specificIssues)
         in fromIntegral (min remainingCp uncoveredFailures)

      catchAllIssue =
        ( [ functionIncorrectWithMessage
              catchAllDeduction
              "run"
              ("Additional test failures (" ++ show uncoveredFailures ++ " failures)")
            | catchAllDeduction > 0 && uncoveredFailures > 0
          ]
        )
   in nub $ specificIssues ++ catchAllIssue

-- | Detect printDateTime issues from test results
detectPrintIssues :: [TestResult] -> [Issue]
detectPrintIssues results =
  let failedTests = filter (not . testPassed) results
      hasUndefined =
        any
          ( \t ->
              "undefined" `isInfixOf` testMessage t
                || "Exception" `isInfixOf` testMessage t
          )
          failedTests
      allFailed = not (null failedTests) && length failedTests == length results

      -- Check for specific formatting issues
      hasPrintMismatch =
        not hasUndefined
          && any (\t -> "Printed as" `isInfixOf` testMessage t) failedTests

      specificIssues
        | hasUndefined = [functionNotImplemented 6 "printDateTime"]
        | allFailed =
            [ functionIncorrectWithMessage
                6
                "printDateTime"
                "All test cases failed. Check your implementation carefully."
            ]
        | otherwise = [printerFormattingIncorrect | hasPrintMismatch]

      -- Catch-all for any remaining failures (round up per failure = 1 pt)
      uncoveredFailures =
        if null specificIssues
          then 0
          else length failedTests - length (filter (\t -> "Printed as" `isInfixOf` testMessage t) failedTests)

      catchAllDeduction =
        let remainingCp = 6 - sum (map deduction specificIssues)
         in fromIntegral (min remainingCp (ceiling (fromIntegral uncoveredFailures) :: Int))

      catchAllIssue =
        ( [ functionIncorrectWithMessage
              catchAllDeduction
              "printDateTime"
              ("Additional test failures (" ++ show uncoveredFailures ++ " failures)")
            | catchAllDeduction > 0 && uncoveredFailures > 0
          ]
        )
   in nub $ specificIssues ++ catchAllIssue

-- | Test Ex 5: checkDateTime
testCheckDateTimeValidation :: IO ExerciseGrade
testCheckDateTimeValidation = do
  putStrLn ""
  putStrLn "Testing Exercise 5: checkDateTime..."

  let validDates =
        [ ("20101231T230000", "End of year (hour=23)"),
          ("20120229T112600", "Leap year Feb 29 (2012)"),
          ("19970610T172345Z", "Normal date in June"),
          ("20000229T000000", "Year 2000 leap year (divisible by 400)"),
          ("20040229T235959", "Year 2004 leap year (hour=23)"),
          ("20080229T120000", "Year 2008 leap year"),
          ("19960229T120000", "Year 1996 leap year"),
          ("09960201T120000", "Year <1000"),
          ("00010201T120000", "Year 1"),
          ("20241231T235959", "Valid end of year with hour=23"),
          ("99991231T235959", "Year 9999 at last possible second, maximum valid year")
        ]

  let invalidDates =
        [ ("20101931T230000", "Invalid month 19"),
          ("20100229T112600", "Non-leap year Feb 29 (2010)"),
          ("19970610T172395Z", "Invalid seconds 95"),
          ("20040230T120000", "Invalid Feb 30"),
          ("20100431T120000", "Invalid Apr 31 (April has 30 days)"),
          ("20100631T120000", "Invalid Jun 31 (June has 30 days)"),
          ("20100931T120000", "Invalid Sep 31 (September has 30 days)"),
          ("20101131T120000", "Invalid Nov 31 (November has 30 days)"),
          ("20101200T120000", "Invalid day 0"),
          ("20101312T120000", "Invalid month 13"),
          ("20101215T240000", "Invalid hour 24"),
          ("20101215T236000", "Invalid minute 60"),
          ("20101215T235960", "Invalid second 60"),
          ("21000229T120000", "Non-leap year 2100 Feb 29 (divisible by 100, not 400)"),
          ("19000229T120000", "Non-leap year 1900 Feb 29 (divisible by 100, not 400)"),
          ("20100001T120000", "Invalid month 0"),
          ("20100100T120000", "Invalid day 0"),
          ("20100132T120000", "Day 32 in January (31 days max)"),
          ("20100833T120000", "Day 33 in August (31 days max)"),
          ("00001231T235959", "Year 0 is invalid (no year zero in Gregorian)"),
          ("20100532T120000", "May 32 is invalid (May has 31 days)"),
          ("20100732T120000", "July 32 is invalid (July has 31 days)"),
          ("20101032T120000", "October 32 is invalid (October has 31 days)"),
          ("20101232T120000", "December 32 is invalid (December has 31 days)"),
          ("20030229T120000", "Non-leap year 2003 Feb 29"),
          ("20010229T120000", "Non-leap year 2001 Feb 29"),
          ("18000229T120000", "Non-leap year 1800 Feb 29 (divisible by 100, not 400)")
        ]

  validResults <- mapM (testCheckDateTimeCase True) validDates
  invalidResults <- mapM (testCheckDateTimeCase False) invalidDates

  let allResults = validResults ++ invalidResults
      passCount = length $ filter testPassed allResults
      totalCount = length allResults

      -- Build detailed feedback
      failedTests = filter (not . testPassed) allResults
      testDetails =
        if null failedTests
          then []
          else
            ["", "Failed validation tests:"]
              ++ map formatFailedTest failedTests

  let issues = detectCheckDateTimeIssues allResults
      feedback = ("Passed " ++ show passCount ++ " / " ++ show totalCount ++ " validation tests") : testDetails

  return $ createExerciseGrade "5" "checkDateTime" 8 issues feedback

-- | Detect checkDateTime issues
detectCheckDateTimeIssues :: [TestResult] -> [Issue]
detectCheckDateTimeIssues results =
  let failedTests = filter (not . testPassed) results
      hasUndefined =
        any
          ( \t ->
              "undefined" `isInfixOf` testMessage t
                || "Exception" `isInfixOf` testMessage t
          )
          failedTests
      -- Check if all tests fail (likely returns False for everything or is undefined)
      allFailed = not (null failedTests) && length failedTests == length results

      -- Check for "always returns False" pattern
      validDatesFailed =
        filter
          ( \t ->
              "Expected True" `isInfixOf` testMessage t
          )
          failedTests
      invalidDatesPassed =
        filter
          (\t -> "Expected False" `isInfixOf` testMessage t)
          failedTests
      alwaysReturnsFalse = length validDatesFailed >= 5 && length invalidDatesPassed >= 15

      -- Categorize failures by type
      leapYearFailures = filter isLeapYearRelated failedTests
      hourFailures = filter isHourRelated failedTests
      minuteFailures = filter isMinuteRelated failedTests
      secondFailures = filter isSecondRelated failedTests
      yearRangeFailures = filter isYearRangeRelated failedTests
      monthFailures = filter isMonthRelated failedTests
      dayFailures = filter isDayRelated failedTests

      -- Identify specific issues
      hasLeapYearIssue = not (null leapYearFailures)
      hasHourIssue = not (null hourFailures)
      hasMinuteIssue = not (null minuteFailures)
      hasSecondIssue = not (null secondFailures)
      hasYearRangeIssue = not (null yearRangeFailures)
      hasMonthIssue = not (null monthFailures)
      hasDayIssue = not (null dayFailures)

      specificIssues
        | hasUndefined = [functionNotImplemented 8 "checkDateTime"]
        | allFailed =
            [ functionIncorrectWithMessage
                8
                "checkDateTime"
                "All test cases failed. Your function may always return True or False, or have fundamental logic errors."
            ]
        | alwaysReturnsFalse =
            [ functionIncorrectWithMessage
                7
                "checkDateTime"
                "Your function appears to always return False. Ensure you're checking conditions correctly and returning True for valid dates/times."
            ]
        | otherwise =
            (if hasLeapYearIssue then [createLeapYearIssue leapYearFailures] else [])
              ++ (if hasHourIssue then [createHourIssue hourFailures] else [])
              ++ (if hasMinuteIssue then [createMinuteIssue minuteFailures] else [])
              ++ ([createSecondIssue secondFailures | hasSecondIssue])
              ++ ([createYearRangeIssue yearRangeFailures | hasYearRangeIssue])
              ++ ([createMonthIssue monthFailures | hasMonthIssue])
              ++ ([createDayIssue dayFailures | hasDayIssue])

      -- Count covered failures
      coveredFailures =
        concat
          [ leapYearFailures,
            hourFailures,
            minuteFailures,
            secondFailures,
            yearRangeFailures,
            monthFailures,
            dayFailures
          ]

      uncoveredFailures = filter (`notElem` coveredFailures) failedTests

      catchAllDeduction = min 2 (fromIntegral (length uncoveredFailures))

      catchAllIssue =
        ( [ functionIncorrectWithMessage
              catchAllDeduction
              "checkDateTime"
              ("Additional validation failures (" ++ show (length uncoveredFailures) ++ " failures)")
            | catchAllDeduction > 0
          ]
        )
   in nub $ specificIssues ++ catchAllIssue

isLeapYearRelated :: TestResult -> Bool
isLeapYearRelated t =
  let name = testName t
      msg = testMessage t
   in -- Only consider it a leap year issue if Feb 29 is explicitly mentioned
      -- or if "leap year" is in the description
      ("Feb 29" `isInfixOf` name || "leap year" `isInfixOf` name)
        -- Exclude tests that are about something else
        && not ("hour=23" `isInfixOf` name)
        && not ("hour 24" `isInfixOf` name)

isHourRelated :: TestResult -> Bool
isHourRelated t =
  let name = testName t
      msg = testMessage t
   in ("hour=23" `isInfixOf` name || "hour 24" `isInfixOf` name || "Invalid hour" `isInfixOf` name)
        || ("T23" `isInfixOf` name && "Expected True" `isInfixOf` msg)

isMinuteRelated :: TestResult -> Bool
isMinuteRelated t = "minute" `isInfixOf` testName t || "Invalid minute" `isInfixOf` testName t

isSecondRelated :: TestResult -> Bool
isSecondRelated t = "second" `isInfixOf` testName t || "Invalid second" `isInfixOf` testName t

isYearRangeRelated :: TestResult -> Bool
isYearRangeRelated t =
  let name = testName t
   in ("Year 0" `isInfixOf` name || "Year 10000" `isInfixOf` name || "Year 9999" `isInfixOf` name)
        -- But not if it's primarily about something else
        && not ("hour=23" `isInfixOf` name)

isMonthRelated :: TestResult -> Bool
isMonthRelated t =
  let name = testName t
   in ("Invalid month" `isInfixOf` name || "month 0" `isInfixOf` name || "month 13" `isInfixOf` name)
        && not ("Feb 29" `isInfixOf` name)

isDayRelated :: TestResult -> Bool
isDayRelated t =
  let name = testName t
   in ( ("Day " `isInfixOf` name || "day " `isInfixOf` name)
          && ("32" `isInfixOf` name || "33" `isInfixOf` name || "31" `isInfixOf` name || "day 0" `isInfixOf` name)
      )
        || ("Apr 31" `isInfixOf` name || "Jun 31" `isInfixOf` name || "Sep 31" `isInfixOf` name || "Nov 31" `isInfixOf` name)

-- Issue creators with detailed messages
createLeapYearIssue :: [TestResult] -> Issue
createLeapYearIssue failures =
  let deduction = min 4 (fromIntegral (length failures))
      exampleFailures = take 3 failures
      testList = unlines $ map (\t -> "  - " ++ testName t) exampleFailures
   in functionIncorrectWithMessage
        deduction
        "checkDateTime"
        ( "Leap year validation incorrect\n"
            ++ "Your checkDateTime doesn't correctly validate leap years.\n"
            ++ "Failed tests:\n"
            ++ testList
            ++ "The correct rule: A year is a leap year if:\n"
            ++ "  - It's divisible by 400, OR\n"
            ++ "  - It's divisible by 4 AND NOT divisible by 100"
        )

createHourIssue :: [TestResult] -> Issue
createHourIssue failures =
  let deduction = min 2 (fromIntegral (length failures))
      hasHour23Issue = any (\t -> "hour=23" `isInfixOf` testName t && "Expected True" `isInfixOf` testMessage t) failures
      hasHour24Issue = any (\t -> "hour 24" `isInfixOf` testName t && "Expected False" `isInfixOf` testMessage t) failures
      message
        | hasHour23Issue = "Hour validation incorrect: Hour 23 is valid but being rejected. Check that hours can be 0-23 (use < 24, not < 23)."
        | hasHour24Issue = "Hour validation incorrect: Hour 24 should be rejected. Valid hours are 0-23."
        | otherwise = "Hour validation has issues with boundary cases."
   in functionIncorrectWithMessage deduction "checkDateTime" message

createMinuteIssue :: [TestResult] -> Issue
createMinuteIssue failures =
  let deduction = min 2 (fromIntegral (length failures))
   in functionIncorrectWithMessage
        deduction
        "checkDateTime"
        "Minute validation incorrect: Valid minutes are 0-59."

createSecondIssue :: [TestResult] -> Issue
createSecondIssue failures =
  let deduction = min 2 (fromIntegral (length failures))
   in functionIncorrectWithMessage
        deduction
        "checkDateTime"
        "Second validation incorrect: Valid seconds are 0-59."

createYearRangeIssue :: [TestResult] -> Issue
createYearRangeIssue failures =
  let deduction = min 2 (fromIntegral (length failures))
      hasYear0Issue = any (\t -> "Year 0" `isInfixOf` testName t) failures
      hasYear10000Issue = any (\t -> "Year 10000" `isInfixOf` testName t) failures
      message =
        "Year validation incomplete:\n"
          ++ (if hasYear0Issue then "  - Year 0 doesn't exist in Gregorian calendar (must be > 0)\n" else "")
          ++ (if hasYear10000Issue then "  - Years must fit in 4 digits (must be <= 9999)\n" else "")
   in functionIncorrectWithMessage deduction "checkDateTime" message

createMonthIssue :: [TestResult] -> Issue
createMonthIssue failures =
  let deduction = min 2 (fromIntegral (length failures))
   in functionIncorrectWithMessage
        deduction
        "checkDateTime"
        "Month validation incorrect: Valid months are 1-12."

createDayIssue :: [TestResult] -> Issue
createDayIssue failures =
  let deduction = min 2 (fromIntegral (length failures))
      exampleFailures = take 3 failures
      testList = unlines $ map (\t -> "  - " ++ testName t) exampleFailures
   in functionIncorrectWithMessage
        deduction
        "checkDateTime"
        ( "Day validation incorrect:\n"
            ++ testList
            ++ "Check that days are validated against the correct maximum for each month."
        )

-- | Test a single checkDateTime case
testCheckDateTimeCase :: Bool -> (String, String) -> IO TestResult
testCheckDateTimeCase expected (input, description) = do
  catch
    ( do
        parsedDt <- evaluate (runSafe parseDateTime input)
        case parsedDt of
          Nothing -> return $ TestResult description False "Couldn't parse input"
          Just dt -> do
            result <- evaluate (checkDateTime dt)
            if result == expected
              then return $ TestResult description True "Validation correct"
              else return $ TestResult description False ("Expected " ++ show expected ++ " but got " ++ show result)
    )
    ( \(e :: SomeException) ->
        return $ TestResult description False ("Exception: " ++ show e)
    )
