module ICalTest.CalendarTest where

-- 3rd party libraries
import Control.Exception (SomeException (SomeException), catch, evaluate)
import Control.Monad (join)
import Data.List (isInfixOf, nub)
import Data.Maybe (isJust, isNothing)
import System.IO

-- System under test
import ParseLib.Derived (Parser, eof, parse)
import ICal.DateTime
import ICal.Calendar
  ( Calendar,
    lexCalendar,
    parseCalendar,
    printCalendar,
  )

-- Other tester modules
import ICalTest.Grading
import ICalTest.SafeRun
import ICalTest.Timeout

readCalendar :: FilePath -> IO (Maybe Calendar)
readCalendar path = do
  string <- readFileWindows path
  parseCalendarSafe' string

-- ugly hack
readFileWindows :: FilePath -> IO String
readFileWindows p = readFile p >>= return . concatMap (\s -> if s == '\n' then "\r\n" else [s]) . filter (/= '\r')

-- | Test result for a single test case
data TestResult = TestResult
  { testName :: String,
    testPassed :: Bool,
    testMessage :: String
  }
  deriving (Show, Eq)

-- Issue definitions are imported from Grading module

-- | Test Ex 7: Lexer and Parser
testLexerParser :: IO ExerciseGrade
testLexerParser = do
  putStrLn ""
  putStrLn "Testing Exercise 7: lexCalendar and parseCalendar..."

  let testFiles =
        [ ("examples/bastille.ics", True, "Standard calendar"),
        -- Disabled for 2025/2026 because spec did not clearly state that (UID, DTSTART, DTEND) were required
          -- ("examples/bastille-missing-requirement.ics", False, "Missing required property"),
          ("examples/bastille-double-optional.ics", False, "Duplicate optional property"),
          ("examples/bastille-permutation-1.ics", True, "Property permutation 1"),
          ("examples/bastille-permutation-2.ics", True, "Property permutation 2"),
          ("examples/bastille-permutation-3.ics", True, "Property permutation 3"),
          ("examples/newyear.ics", True, "Multiple events"),
          ("examples/rooster_infotc.ics", True, "Large calendar (56 events)"),
          ("examples/multiline.ics", True, "Line folding")
        ]

  results <- mapM testCalendarFile testFiles

  -- If lexer completely failed, test with normalized line endings to distinguish
  -- line-ending issues from lexer logic issues
  let lexerFailed = any (\t -> "Lexer returned Nothing" == testMessage t) $ filter (not . testPassed) results
  normalizedWorks <-
    if lexerFailed
      then do
        putStrLn "  → Testing with normalized line endings (\\n instead of \\r\\n)..."
        result <- testWithNormalizedLineEndings "examples/bastille.ics"
        if result
          then putStrLn "Lexer works with normalized input - only line-ending issue!"
          else putStrLn "Lexer fails even with normalized input - logic issue"
        return result
      else return False

  let passCount = length $ filter testPassed results
      totalCount = length results

      -- Build detailed feedback
      failedTests = filter (not . testPassed) results
      testDetails =
        if null failedTests
          then []
          else
            ["", "Failed parsing tests:"]
              ++ map formatFailedTest failedTests

      issues = detectLexerParserIssues results normalizedWorks
      feedback = ("Passed " ++ show passCount ++ " / " ++ show totalCount ++ " calendar tests") : testDetails

  return $ createExerciseGrade "7" "lexCalendar and parseCalendar" 18 issues feedback

-- Format a failed test for display
formatFailedTest :: TestResult -> String
formatFailedTest t =
  "  Failed | "
    ++ testName t
    ++ (if null (testMessage t) then "" else " - " ++ testMessage t)

-- | Test parsing a calendar file
testCalendarFile :: (String, Bool, String) -> IO TestResult
testCalendarFile (path, shouldParse, description) = do
  catch (testCalendarFileInner path shouldParse description) handler
  where
    handler :: SomeException -> IO TestResult
    handler e
      | "undefined" `isInfixOf` show e =
          return $ TestResult description False "Function not implemented (undefined)"
      | otherwise =
          return $ TestResult description False ("Exception during lexing/parsing: " ++ show e)

testCalendarFileInner :: String -> Bool -> String -> IO TestResult
testCalendarFileInner path shouldParse description = do
  content <- readFileWindows path
  lexResult <- safeRun lexCalendar content
  case lexResult of
    Nothing -> return $ TestResult description (not shouldParse) "Lexer returned Nothing"
    Just tokens ->
      if null tokens && shouldParse
        then return $ TestResult description False "Lexer returned empty token list"
        else do
          putStrLn $ "Parsing file " ++ path
          parseResult <- safeRun parseCalendar tokens
          case parseResult of
            Nothing -> return $ TestResult description (not shouldParse) "Parser returned Nothing"
            Just cal -> do
              let len = length (show cal)
              if len >= 0 -- Always true, but forces evaluation
                then return $ TestResult description shouldParse "Successfully parsed"
                else return $ TestResult description False "Impossible"

forceWindowsLineEndings :: String -> String
forceWindowsLineEndings = concatMap (\s -> if s == '\n' then "\r\n" else [s]) . filter (/= '\r')

-- | Test if lexer works with normalized line endings (just \n instead of \r\n)
testWithNormalizedLineEndings :: FilePath -> IO Bool
testWithNormalizedLineEndings path = do
  catch (tryParse path) handleError
  where
    tryParse p = do
      content <- readFile p -- Read without normalizing to \r\n
      let normalizedContent = filter (/= '\r') content -- Remove any \r characters
      lexResult <- safeRun lexCalendar normalizedContent
      case lexResult of
        Nothing -> return False
        Just tokens -> do
          parseResult <- safeRun parseCalendar tokens
          return $ case parseResult of
            Nothing -> False
            Just _ -> True

    handleError :: SomeException -> IO Bool
    handleError _ = return False -- If it crashes (e.g., 'error' call), return False

-- | Detect lexer/parser issues
detectLexerParserIssues :: [TestResult] -> Bool -> [Issue]
detectLexerParserIssues results normalizedWorks =
  let failedTests = filter (not . testPassed) results

      hasNotImplemented =
        any (\t -> "not implemented" `isInfixOf` testMessage t || "undefined" `isInfixOf` testMessage t) failedTests

      allLexerFailed =
        not (null failedTests)
          && all
            ( \t ->
                "Lexer returned Nothing" == testMessage t
                  || "Lexer returned empty token list" == testMessage t
                  || "not implemented" `isInfixOf` testMessage t
            )
            failedTests

      -- If not implemented, deduct full points
      notImplementedIssue
        | hasNotImplemented && allLexerFailed =
            [ uncurry3
                Issue
                ( 18,
                  "lexCalendar (and possibly parseCalendar) not implemented",
                  "The function lexCalendar appears to not be implemented (returns undefined or throws an exception). Since the lexer fails, parseCalendar cannot be tested either.\n\nPlease implement this function according to the assignment specifications.\n"
                )
            ]
        | hasNotImplemented =
            [ uncurry3
                Issue
                ( 12,
                  "parseCalendar not implemented",
                  "The function parseCalendar appears to not be implemented (returns undefined or throws an exception).\n\nPlease implement this function according to the assignment specifications.\n"
                )
            ]
        | otherwise = []

      allParserFailed =
        any (\t -> "Parser returned Nothing" == testMessage t && testPassed t == False) failedTests

      -- Only check other issues if functions are implemented
      hasEmptyTokenList =
        not hasNotImplemented
          && any (\t -> "empty token list" `isInfixOf` testMessage t) failedTests

      failedValid = filter (\t -> not (testPassed t) && "Line folding" `isInfixOf` testName t) results
      hasLineFoldingIssue = not hasNotImplemented && not (null failedValid)

      hasParserThrewException =
        not hasNotImplemented
          && any (\t -> not (testPassed t) && "threw exception" `isInfixOf` testMessage t) results

      hasParserAcceptedInvalid =
        not hasNotImplemented
          && any
            ( \t ->
                not (testPassed t)
                  && "Successfully parsed" `isInfixOf` testMessage t
                  && ( "Missing required property" `isInfixOf` testName t
                         || "Duplicate optional property" `isInfixOf` testName t
                     )
            )
            results

      hasParserReturnedNothingOnValid =
        not hasNotImplemented
          && any
            (\t -> not (testPassed t) && "Parser returned Nothing" `isInfixOf` testMessage t && not ("Missing required property" `isInfixOf` testName t))
            results

      hasLineEndingIssueOnly = not hasNotImplemented && allLexerFailed && normalizedWorks && not hasEmptyTokenList
   in if not (null notImplementedIssue)
        then notImplementedIssue
        else
          nub $
            ([lexerLineEndingIssue | hasLineEndingIssueOnly])
              ++ ([functionNotImplemented 6 "lexCalendar" | hasNotImplemented && allLexerFailed])
              ++ ([functionNotImplemented 12 "parseCalendar" | hasNotImplemented && not allLexerFailed])
              -- Then other issues
              ++ ([lexerLineEndingIssue | hasLineEndingIssueOnly])
              ++ ([functionNotImplemented 6 "lexCalendar" | not hasNotImplemented && hasEmptyTokenList])
              ++ ([lexerReturnsNothing | not hasNotImplemented && allLexerFailed && not normalizedWorks && not hasEmptyTokenList])
              ++ ([lexerNoLineFolding | hasLineFoldingIssue])
              ++ ([parserUsesError | hasParserThrewException])
              ++ ([parserMissingValidation | hasParserAcceptedInvalid && not hasParserThrewException])
              ++ ([functionNotImplemented 12 "parseCalendar" | not hasNotImplemented && hasParserReturnedNothingOnValid])
              ++ ([functionIncorrect 2 "parseCalendar" | not (null failedTests) && not hasNotImplemented && not hasParserAcceptedInvalid && not hasParserReturnedNothingOnValid && not hasParserThrewException])

-- | Test Ex 8: printCalendar
testPrintCalendar :: IO ExerciseGrade
testPrintCalendar = do
  putStrLn ""
  putStrLn "Testing Exercise 8: printCalendar..."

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
          "8"
          "printCalendar"
          12
          [cannotTestDueToDependency "printCalendar" ["lexCalendar", "parseCalendar"] 12]
          ["Cannot test: lexCalendar or parseCalendar is not implemented"]
    else do
      -- First check if printCalendar is implemented by trying it on a simple calendar
      isPrintImplemented <-
        catch
          ( do
              content <- readFileWindows "examples/bastille.ics"
              parseCalendarSafe' content >>= \case
                Just cal -> do
                  (timeoutEval $ printCalendar cal) >>= \case
                    Nothing -> return $ False
                    Just pc -> do
                      printed <- evaluate pc
                      _ <- evaluate (length printed) -- Force full evaluation
                      return True
          )
          ( \(e :: SomeException) -> do
              let errMsg = show e
              return $ not ("undefined" `isInfixOf` errMsg || "Prelude.undefined" `isInfixOf` errMsg)
          )

      if not isPrintImplemented
        then
          return $
            createExerciseGrade
              "8"
              "printCalendar"
              12
              [functionNotImplemented 12 "printCalendar"]
              ["printCalendar is not implemented (returns undefined or throws exception)"]
        else do
          let testFiles =
                [ "examples/bastille.ics",
                  "examples/bastille-permutation-1.ics",
                  "examples/newyear.ics",
                  "examples/rooster_infotc.ics"
                ]

          results <- mapM testPrintCalendarFile testFiles

          -- Check line lengths
          lineLengthResults <- mapM checkLineLengths testFiles

          let allResults = results ++ lineLengthResults
              passCount = length $ filter testPassed allResults
              totalCount = length allResults

              -- Build detailed feedback
              failedTests = filter (not . testPassed) allResults
              testDetails =
                if null failedTests
                  then []
                  else
                    ["", "Failed print tests:"]
                      ++ map formatFailedTest failedTests
              issues = detectPrintIssues allResults
              feedback = ("Passed " ++ show passCount ++ " / " ++ show totalCount ++ " print tests") : testDetails

          return $ createExerciseGrade "8" "printCalendar" 12 issues feedback

-- | Test parse-print-parse roundtrip
testPrintCalendarFile :: String -> IO TestResult
testPrintCalendarFile path = do
  catch
    ( do
        content <- readFileWindows path
        parseCalendarSafe' content >>= \case
          Nothing -> return $ TestResult path False "Couldn't parse original"
          Just cal -> do
            (timeoutEval $ printCalendar cal) >>= \case
              Nothing -> return $ TestResult (path ++ " (line length)") False "Timed out"
              Just pc -> do
                printed <- evaluate (forceWindowsLineEndings pc)
                _ <- evaluate (length printed) -- Force evaluation
                parseCalendarSafe' printed >>= \case
                  Nothing -> return $ TestResult path False "Couldn't parse printed version"
                  Just cal2 ->
                    return $
                      TestResult
                        path
                        (cal == cal2)
                        ( if cal == cal2
                            then "Roundtrip successful"
                            else "Roundtrip failed - calendars don't match"
                        )
    )
    ( \(e :: SomeException) ->
        return $ TestResult path False ("Exception during printing: " ++ show e)
    )

-- | Check line lengths in printed calendar
checkLineLengths :: String -> IO TestResult
checkLineLengths path = do
  catch
    ( do
        content <- readFileWindows path
        parseCalendarSafe' content >>= \case
          Nothing -> return $ TestResult (path ++ " (line length)") True "Skipped (can't parse)"
          Just cal -> do
            (timeoutEval $ printCalendar cal) >>= \case
              Nothing -> return $ TestResult (path ++ " (line length)") False "Timed out"
              Just pc -> do
                printed <- evaluate pc
                _ <- evaluate (length printed) -- Force evaluation
                let linesList = map (filter (`notElem` "\r\n")) (lines printed)
                    longLines = filter ((> 42) . length) linesList
                return $
                  TestResult
                    (path ++ " (line length)")
                    (null longLines)
                    (if null longLines then "All lines ≤ 42 chars" else show (length longLines) ++ " lines too long")
    )
    ( \(e :: SomeException) ->
        return $ TestResult (path ++ " (line length)") False ("Exception: " ++ show e)
    )

-- | Detect print issues
detectPrintIssues :: [TestResult] -> [Issue]
detectPrintIssues results =
  let hasLineTooLong = any (\t -> "too long" `Data.List.isInfixOf` testMessage t) $ filter (not . testPassed) results
      hasRoundtripFail = any (\t -> "Roundtrip" `Data.List.isInfixOf` testName t && not (testPassed t)) results
      hasParseFail = filter (\t -> "Couldn't parse" `Data.List.isInfixOf` testMessage t) $ filter (not . testPassed) results

      -- Check if function is not implemented (all tests fail or returns parse errors only)
      failedTests = filter (not . testPassed) results
      allFailed = not (null failedTests) && all (\t -> "Couldn't parse" `Data.List.isInfixOf` testMessage t) failedTests

      -- Additional heuristics: if printed version can't be parsed we probably failed folding/formatting
      hasPrintedUnparseable =
        filter
          (\t -> not (testPassed t) && ("Couldn't parse printed" `Data.List.isInfixOf` testMessage t || "Couldn't parse printed version" `Data.List.isInfixOf` testMessage t))
          results
   in nub $
        ([printerLineTooLong | hasLineTooLong])
          ++ ([printerNoLineFolding | hasRoundtripFail])
          ++ ([functionNotImplemented 12 "printCalendar" | allFailed])
          ++ ([functionIncorrect (Prelude.fromIntegral $ length hasPrintedUnparseable + length hasParseFail) "printCalendar" | (not . null) hasPrintedUnparseable || ((not . null) hasParseFail && not allFailed)])
