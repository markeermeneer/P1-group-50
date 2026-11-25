
-- Reference parser for DateTime etc.

-- Advice for students: try to solve the exercises yourself,
-- without peeking at this file (or asking an LLM).
--
-- Copying code will not teach you the skills you need for this course!

module ICalTest.DateTimeSafe where

-- 3rd party libraries
import Control.Applicative

-- System under test
import ParseLib.Derived

-- N.B. is is not robust to just import the student's DateTime types,
-- since they might have been modified
data DateTime = DateTime
  { date :: Date,
    time :: Time,
    utc :: Bool
  }
  deriving (Eq, Ord, Show)
data Date = Date
  { year :: Year,
    month :: Month,
    day :: Day
  }
  deriving (Eq, Ord, Show)
newtype Year = Year {runYear :: Int} deriving (Eq, Ord, Show)
newtype Month = Month {runMonth :: Int} deriving (Eq, Ord, Show)
newtype Day = Day {runDay :: Int} deriving (Eq, Ord, Show)
data Time = Time
  { hour :: Hour,
    minute :: Minute,
    second :: Second
  }
  deriving (Eq, Ord, Show)
newtype Hour = Hour {runHour :: Int} deriving (Eq, Ord, Show)
newtype Minute = Minute {runMinute :: Int} deriving (Eq, Ord, Show)
newtype Second = Second {runSecond :: Int} deriving (Eq, Ord, Show)

-- Safe version of parseDateTime
parseDateTimeSafe :: Parser Char DateTime
parseDateTimeSafe = DateTime <$> parseDateSafe <* symbol 'T' <*> parseTimeSafe <*> parseUTCSafe

-- Use <<|> to return only one result
parseUTCSafe :: Parser Char Bool
parseUTCSafe = (True <$ symbol 'Z') <<|> succeed False

-- Parse date with exactly 8 digits (YYYYMMDD)
parseDateSafe :: Parser Char Date
parseDateSafe = Date <$> parseYearSafe <*> parseMonthSafe <*> parseDaySafe

-- Parse exactly 4 digits for year
parseYearSafe :: Parser Char Year
parseYearSafe = toYear <$> newdigit <*> newdigit <*> newdigit <*> newdigit

toYear :: Int -> Int -> Int -> Int -> Year
toYear a b c d = Year (1000 * a + 100 * b + 10 * c + d)

-- Parse exactly 2 digits for month
parseMonthSafe :: Parser Char Month
parseMonthSafe = toTimeComponent Month <$> newdigit <*> newdigit

-- Parse exactly 2 digits for day
parseDaySafe :: Parser Char Day
parseDaySafe = toTimeComponent Day <$> newdigit <*> newdigit

-- Parse time with exactly 6 digits (HHMMSS)
parseTimeSafe :: Parser Char Time
parseTimeSafe = Time <$> parseHourSafe <*> parseMinuteSafe <*> parseSecondSafe

-- Parse exactly 2 digits for hour
parseHourSafe :: Parser Char Hour
parseHourSafe = toTimeComponent Hour <$> newdigit <*> newdigit

-- Parse exactly 2 digits for minute
parseMinuteSafe :: Parser Char Minute
parseMinuteSafe = toTimeComponent Minute <$> newdigit <*> newdigit

-- Parse exactly 2 digits for second
parseSecondSafe :: Parser Char Second
parseSecondSafe = toTimeComponent Second <$> newdigit <*> newdigit

-- Helper: combine two single digits into a value with constructor
toTimeComponent :: (Int -> a) -> Int -> Int -> a
toTimeComponent constructor a b = constructor (10 * a + b)

-- Run function with proper EOF checking
runSafe :: Parser a b -> [a] -> Maybe b
runSafe parser input = case parse (parser <* eof) input of
  [] -> Nothing
  ((result, _) : _) -> Just result

-- Print DateTime back to string format
printDateTimeSafe :: DateTime -> String
printDateTimeSafe (DateTime {date = d, time = t, utc = u}) =
  printDate d ++ "T" ++ printTime t ++ (if u then "Z" else "")
  where
    printDate :: Date -> String
    printDate (Date {year = y, month = mo, day = da}) =
      pad4 (runYear y) ++ pad2 (runMonth mo) ++ pad2 (runDay da)

    printTime :: Time -> String
    printTime (Time {hour = h, minute = min, second = s}) =
      pad2 (runHour h) ++ pad2 (runMinute min) ++ pad2 (runSecond s)

    -- Pad to exactly 2 digits
    pad2 :: Int -> String
    pad2 n
      | n < 0 = "00" -- Invalid, but handle gracefully
      | n < 10 = '0' : show n
      | n < 100 = show n
      | otherwise = take 2 (show n) -- Truncate if too large

    -- Pad to exactly 4 digits
    pad4 :: Int -> String
    pad4 n
      | n < 0 = "0000" -- Invalid, but handle gracefully
      | n < 10 = "000" ++ show n
      | n < 100 = "00" ++ show n
      | n < 1000 = "0" ++ show n
      | n < 10000 = show n
      | otherwise = take 4 (show n) -- Truncate if too large

-- Parse and print roundtrip
parsePrintSafe :: String -> Maybe String
parsePrintSafe s = printDateTimeSafe <$> runSafe parseDateTimeSafe s

-- Validate DateTime
checkDateTimeSafe :: DateTime -> Bool
checkDateTimeSafe (DateTime {date = d, time = t, utc = _}) =
  validDate d && validTime t

validDate :: Date -> Bool
validDate (Date {year = Year y, month = Month m, day = Day d})
  | y < 0 = False
  | m < 1 || m > 12 = False
  | d < 1 || d > daysInMonth m y = False
  | otherwise = True

daysInMonth :: Int -> Int -> Int
daysInMonth m y
  | m == 2 = if isLeapYear y then 29 else 28
  | m `elem` [4, 6, 9, 11] = 30
  | otherwise = 31

isLeapYear :: Int -> Bool
isLeapYear y = (y `mod` 4 == 0 && y `mod` 100 /= 0) || (y `mod` 400 == 0)

validTime :: Time -> Bool
validTime (Time {hour = Hour h, minute = Minute m, second = Second s}) =
  h >= 0
    && h <= 23
    && m >= 0
    && m <= 59
    && s >= 0
    && s <= 59