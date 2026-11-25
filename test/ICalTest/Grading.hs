module ICalTest.Grading where

-- 3rd party libraries
import Data.List (intercalate, nub)
import Data.Maybe (fromMaybe, isNothing)

-- | Grade report for a single exercise
data ExerciseGrade = ExerciseGrade
  { exerciseNum :: String,
    exerciseName :: String,
    maxCp :: Int,
    earnedCp :: Int,
    status :: ExerciseStatus,
    feedback :: [String],
    issues :: [Issue]
  }
  deriving (Show, Eq)

data ExerciseStatus
  = Passed
  | PartialCredit
  | Failed
  | NotAttempted
  deriving (Show, Eq)

-- | Specific issue that causes point deduction
data Issue = Issue
  { deduction :: Int,
    title :: String,
    desc :: String
  }
  deriving (Show, Eq, Ord)

-- | Overall grade report
data GradeReport = GradeReport
  { studentName :: Maybe String,
    exercises :: [ExerciseGrade],
    totalCp :: Int,
    totalMaxCp :: Int,
    summary :: String
  }
  deriving (Show, Eq)

uncurry3 :: (a -> b -> c -> d) -> (a, b, c) -> d
uncurry3 f (x, y, z) = f x y z

-- | Issue with associated point deduction and description
parserUsesInteger =
  uncurry3
    Issue
    ( 3,
      "Possible: Parser may use 'integer' instead of 'newdigit'",
      "Your parser accepts inputs with too many digits (e.g., '199706190T172345Z' with 9 date digits instead of 8).\n\nPossible causes:\n  - Using 'integer' (greedy, consumes multiple digits) instead of 'newdigit' (exactly one digit)\n  - Not properly constraining digit count in your parsing functions\n  - Missing proper sequencing of single-digit parsers\n\nCommon fix: Replace 'integer' with 'newdigit' in parseYear, parseMonth, parseDay, parseHour, parseMinute, and parseSecond. However, if you're already using 'newdigit', check that you're calling it the correct number of times per field."
    )

parserAcceptsInvalidFormat =
  uncurry3
    Issue
    ( 6,
      "Parser accepts some malformed inputs",
      "Your parser accepts some inputs it should reject. Review your parser implementation to ensure it strictly follows the datetime format: YYYYMMDD'T'HHMMSS[Z]"
    )

leapYearLogicIncorrect =
  uncurry3
    Issue
    ( 4,
      "Leap year validation incorrect",
      "Your checkDateTime doesn't correctly validate leap years. These specific tests failed:\n  - Year 1900: Should NOT be a leap year (divisible by 100 but not 400)\n  - Year 2100: Should NOT be a leap year (divisible by 100 but not 400)\n  - Year 2010 Feb 29: Should be invalid (2010 is not a leap year)\n\nThe correct rule: A year is a leap year if:\n  - It's divisible by 400, OR\n  - It's divisible by 4 AND NOT divisible by 100"
    )

monthDaysIncorrect =
  uncurry3
    Issue
    ( 3,
      "Days per month validation incorrect",
      "Your checkDateTime doesn't correctly validate the number of days in each month. These tests failed:\n  - April 31 (April only has 30 days)\n  - June 31 (June only has 30 days)\n  - September 31 (September only has 30 days)\n  - November 31 (November only has 30 days)\n\nRemember: April, June, September, and November have 30 days, not 31."
    )

timeValidationIncorrect =
  uncurry3
    Issue
    ( 4,
      "Time range validation incorrect",
      "Your checkDateTime doesn't correctly validate time ranges. Valid times: hours 0-23, minutes 0-59, seconds 0-59."
    )

lexerReturnsNothing =
  uncurry3
    Issue
    ( 4,
      "Lexer fails on valid calendars",
      "Your lexCalendar returns Nothing on valid calendar files.\n\nPossible causes:\n  - Line ending issues (iCalendar uses \\r\\n, not just \\n)\n  - Missing line folding support (lines split with \\r\\n followed by space)\n  - Token parser consuming too much or too little input\n  - Not handling all required tokens\n\nSuggestion: Test your lexer on the simplest example first (bastille.ics) and ensure each token parser correctly handles \\r\\n line endings. If your lexer works with \\n but fails with \\r\\n, the issue is in your line-ending handling."
    )

lexerLineEndingIssue =
  uncurry3
    Issue
    ( 4,
      "Lexer only handles \\n, not \\r\\n line endings",
      "Good news: Your lexer logic is correct! It successfully parses calendar files when using \\n line endings.\n\nHowever, the iCalendar spec requires \\r\\n (carriage return + newline) for line endings. Your lexer needs to handle \\r\\n properly.\n\nCommon fixes:\n  - Treat \\r as whitespace that can be ignored\n  - Explicitly parse \\r\\n as a line terminator\n  - Use a line-ending parser that accepts both \\n and \\r\\n\n\nThis is a minor fix since your lexer logic is otherwise correct!"
    )

lexerNoLineFolding =
  uncurry3
    Issue
    ( 6,
      "Lexer doesn't handle line folding",
      "The iCalendar spec requires handling line continuation: when a line exceeds 75 characters, it can be split with \\r\\n followed by a space.\n\nExample from multiline.ics:\n  SUMMARY:This is a very long description th\n   at spans over multiple lines.\n\nYour lexer fails on files with such folded lines. In your parseText or token parsers, you need to handle '\\r\\n ' as continuation, not as end-of-value."
    )

parserUsesError =
  uncurry3
    Issue
    ( 3,
      "Parser calls 'error' instead of returning []",
      "Your parser uses 'error' in functions. When validation fails (e.g., missing required property), this crashes the program instead of gracefully returning an empty parse result [].\n\nTo fix: Replace 'error \"message\"' with returning [] or Nothing to indicate parse failure."
    )

parserMissingValidation =
  uncurry3
    Issue
    ( 3,
      "Parser accepts invalid calendars",
      "Your parser accepts calendars that should be rejected:\n  - Calendars with missing required properties (UID, DTSTART, DTEND)\n  - Calendars with duplicate optional properties\n\nYour parseEventContent needs validation logic to check:\n  1. All required properties are present\n  2. Optional properties (DESCRIPTION, SUMMARY, LOCATION) appear at most once\n\nWhen validation fails, the parser should return [] (empty parse result) instead of accepting the invalid input."
    )

printerLineTooLong =
  uncurry3
    Issue
    ( 3,
      "Printer produces lines longer than 42 characters",
      "Your printCalendar should ensure all lines are at most 42 characters long. Lines that exceed this should be folded using \\r\\n followed by a space on the continuation line."
    )

printerNoLineFolding =
  uncurry3
    Issue
    ( 3,
      "Printer doesn't implement line folding correctly",
      "Your printCalendar doesn't correctly fold long lines. The parse-print-parse roundtrip fails, suggesting the line folding format doesn't match what the parser expects."
    )

functionNotImplemented maxCp name =
  uncurry3
    Issue
    ( maxCp, -- Deduct all points for the exercise
      name ++ " not implemented",
      "The function " ++ name ++ " appears to not be implemented (returns undefined or throws an exception).\n\nPlease implement this function according to the assignment specifications."
    )

functionIncorrect deduction name =
  uncurry3
    Issue
    ( deduction,
      name ++ " has bugs",
      "The function " ++ name ++ " is implemented but produces incorrect results on test cases.\n\nPlease review your implementation and test it against the specification."
    )

functionIncorrectWithMessage :: Int -> String -> String -> Issue
functionIncorrectWithMessage deduction name message =
  uncurry3
    Issue
    ( deduction,
      name ++ " has bugs",
      message
    )

parserParsesIncorrectValues =
  uncurry3
    Issue
    ( 6,
      "Parser produces incorrect values on valid inputs",
      "Your parseDateTime produces incorrect DateTime values on some valid datetime strings.\n\nPlease review your parser implementation to ensure it correctly constructs DateTime values according to the specification."
    )

runnerMissingEof =
  uncurry3
    Issue
    ( 6,
      "run accepts partial input (likely missing eof) — Exercise 2",
      "Your `run` implementation returns a result even when input remains (e.g. run p \"aa\" == Just 'a').\n\nThis usually happens when `run` doesn't enforce that the parser consumed the entire input (i.e., you forgot to require eof). Fix by returning a result only when the remaining input is empty (for example, ensure you only accept parse results where the remainder is [] or use `parse (parser <* eof)`).\n\nDeduction: full points for exercise 2 (6 cp)."
    )

basicRunnerFailure =
  uncurry3
    Issue
    ( 6,
      "run produces incorrect results on basic tests — Exercise 2",
      "Your `run` implementation produces incorrect results on basic test cases (e.g., run (symbol 'a') \"a\" should return Just 'a').\n\nPlease review your `run` implementation to ensure it correctly processes the parser and input according to the specification."
    )

alternativesFailure =
  uncurry3
    Issue
    ( 4,
      "Parser alternatives (<|>) not working correctly",
      "Your `run` does not behave as expected with the alternative operator (<|>). The parser should return the FIRST successful parse result.\n\nCommon bugs: Using a function that returns the last element of the parse results instead of the first (e.g., using 'last' instead of 'listToMaybe' or pattern matching on the first element) or you return Nothing if there is more than 1 complete parse.\n\nPlease review your implementation of `run` to ensure it returns the first successful result."
    )

parserRejectsValidInput =
  uncurry3
    Issue
    ( 4,
      "Parser rejects some valid inputs",
      "Your parseDateTime returns Nothing for some valid datetime strings.\n\nPossible causes:\n  - Parser is too strict or has incorrect logic\n  - Missing support for optional UTC marker 'Z'\n  - Incorrect date/time component parsing\n\nPlease test your parser on the failing inputs and trace through the parsing logic."
    )

parserAcceptsWrongSeparator =
  uncurry3
    Issue
    ( 3,
      "Parser accepts wrong separators",
      "Your parser accepts inputs with incorrect separators (e.g., lowercase 't' or other characters instead of uppercase 'T').\n\nThe datetime format requires an uppercase 'T' between date and time. Ensure you use 'symbol 'T'' not 'satisfy' or a case-insensitive parser."
    )

parserMissingTSeparator =
  uncurry3
    Issue
    ( 3,
      "Parser doesn't enforce 'T' separator",
      "Your parser accepts inputs without the required 'T' separator between date and time (e.g., '20101231230000').\n\nMake sure you parse the 'T' separator explicitly: parseDate <* symbol 'T' <*> parseTime"
    )

printerFormattingIncorrect =
  uncurry3
    Issue
    ( 3,
      "Printer produces incorrectly formatted output",
      "Your printDateTime doesn't produce the correct format for some valid DateTimes.\n\nCommon issues:\n  - Not padding numbers with leading zeros (e.g., '1' should be '01')\n  - Incorrect UTC marker handling\n  - Wrong separator between date and time\n\nExpected format: YYYYMMDD'T'HHMMSS[Z] where all numbers are zero-padded."
    )

cannotTestDueToDependency :: String -> [String] -> Int -> Issue
cannotTestDueToDependency funcName deps maxCp =
  uncurry3
    Issue
    ( maxCp, -- Deduct full points if dependencies aren't met
      funcName ++ " cannot be tested",
      "Cannot test " ++ funcName ++ " because the following required function(s) are not implemented: " ++ intercalate ", " deps ++ ".\n\nPlease implement the dependencies first, then this function can be graded."
    )

-- | Create an exercise grade with issues and catch-all for remaining failures
createExerciseGrade :: String -> String -> Int -> [Issue] -> [String] -> ExerciseGrade
createExerciseGrade num name maxPts issues additionalFeedback =
  let uniqueIssues = nub issues
      deductions = sum $ map deduction uniqueIssues
      earned = max 0 (maxPts - deductions)
      stat
        | earned == maxPts = Passed
        | earned > 0 = PartialCredit
        | otherwise = Failed
      fb = additionalFeedback ++ map (\i -> "Issue: " ++ title i ++ "\n  " ++ desc i) uniqueIssues
   in ExerciseGrade num name maxPts earned stat fb uniqueIssues

-- | Create a not attempted exercise
notAttemptedExercise :: String -> String -> Int -> ExerciseGrade
notAttemptedExercise num name maxPts =
  ExerciseGrade num name maxPts 0 NotAttempted ["This exercise was not attempted."] []

-- | Create the full grade report
createGradeReport :: Maybe String -> [ExerciseGrade] -> GradeReport
createGradeReport student exs =
  let total = sum $ map earnedCp exs
      maxTotal = sum $ map maxCp exs
      summaryText = "Total: " ++ show total ++ " / " ++ show maxTotal ++ " cp"
   in GradeReport student exs total maxTotal summaryText

-- | Format the grade report for display
formatGradeReport :: GradeReport -> String
formatGradeReport report =
  unlines $
    [ "=" ++ replicate 78 '=',
      "  B3TC Lab 1 - iCalendar Parser - Grade Report",
      "=" ++ replicate 78 '='
    ]
      ++ ( case studentName report of
             Nothing -> []
             Just name -> ["", "Student: " ++ name]
         )
      ++ [ "",
           summary report,
           "",
           "-" ++ replicate 78 '-',
           ""
         ]
      ++ concatMap formatExercise (exercises report)
      ++ [ "",
           "=" ++ replicate 78 '=',
           "",
           "FINAL GRADE: " ++ show (totalCp report) ++ " / " ++ show (totalMaxCp report) ++ " cp",
           "",
           if totalCp report == totalMaxCp report
             then "Perfect score! Excellent work!"
             else "Total deductions: " ++ show (totalMaxCp report - totalCp report) ++ " cp",
           "",
           "=" ++ replicate 78 '='
         ]

-- | Format a single exercise
formatExercise :: ExerciseGrade -> [String]
formatExercise ex =
  let statusSymbol = case status ex of
        Passed -> "Passed"
        PartialCredit -> "Partial Credit"
        Failed -> "Failed"
        NotAttempted -> "- Not Attempted"
      header =
        statusSymbol
          ++ " - Exercise "
          ++ exerciseNum ex
          ++ ": "
          ++ exerciseName ex
          ++ " ("
          ++ show (earnedCp ex)
          ++ " / "
          ++ show (maxCp ex)
          ++ " cp)"
   in [ header,
        replicate (length header) '-'
      ]
        ++ ( if null (feedback ex)
               then ["No issues found."]
               else feedback ex
           )
        ++ [""]

-- | Generate feedback email
generateEmailReport :: GradeReport -> String
generateEmailReport report =
  unlines $
    [ "Subject: B3TC Lab 1 - iCalendar Parser - Test Results",
      "",
      "Dear student,",
      "",
      "Your submission for B3TC Lab 1 (iCalendar Parser) has been tested.",
      "",
      "Overall Score: " ++ show (totalCp report) ++ " cp / " ++ show (totalMaxCp report) ++ " cp",
      "",
      "Note that this score does not affect your grade for the course.",
      "It is included to provide a measure of your progress through the exercises.",
      ""
    ]
      ++ ( if totalCp report == totalMaxCp report
             then ["Congratulations! You achieved a perfect score!", ""]
             else ["Below you'll find detailed feedback for each exercise.", ""]
         )
      ++ [ "=" ++ replicate 70 '=',
           ""
         ]
      ++ concatMap formatExerciseForEmail (exercises report)
      ++ [ "=" ++ replicate 70 '=',
           "",
           "General Notes:",
           "- Each issue is only counted once, even if it causes multiple test failures",
           "- The points do not count towards your score for the course, they are for information only.",
           "",
           "Best regards,",
           "B3TC Teaching Team"
         ]

formatExerciseForEmail :: ExerciseGrade -> [String]
formatExerciseForEmail ex =
  case status ex of
    NotAttempted -> []
    _ ->
      [ "Exercise " ++ exerciseNum ex ++ ": " ++ exerciseName ex,
        "  Score: " ++ show (earnedCp ex) ++ " / " ++ show (maxCp ex) ++ " cp"
      ]
        ++ ( if status ex == Passed
               then ["  Status: All tests passed!", ""]
               else ["  Status: Some issues found", ""] ++ map ("  " ++) (feedback ex) ++ [""]
           )