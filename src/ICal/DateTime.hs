module ICal.DateTime where

import ParseLib.Derived
import GHC.Base (ZeroBitRep)

-- | "Target" datatype for the DateTime parser, i.e, the parser should produce elements of this type.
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

-- Exercise 1
parseDateTime :: Parser Char DateTime
parseDateTime = DateTime <$> parseDate <*> (symbol 'T' *> parseTime) <*> parseUtc

parseTwoDigits :: (Int -> a) -> Parser Char a
parseTwoDigits constructor =
  (\d1 d2 -> constructor (read [d1, d2])) <$> digit <*> digit

parseFourDigits :: (Int -> a) -> Parser Char a
parseFourDigits constructor =
  (\d1 d2 d3 d4 -> constructor (read [d1, d2, d3, d4]))
    <$> digit <*> digit <*> digit <*> digit

parseSecond :: Parser Char Second
parseSecond = parseTwoDigits Second

parseMinute :: Parser Char Minute
parseMinute = parseTwoDigits Minute

parseHour :: Parser Char Hour
parseHour = parseTwoDigits Hour

parseDay :: Parser Char Day
parseDay = parseTwoDigits Day

parseMonth :: Parser Char Month
parseMonth = parseTwoDigits Month

parseYear :: Parser Char Year
parseYear = parseFourDigits Year

parseTime :: Parser Char Time
parseTime = Time <$> parseHour <*> parseMinute <*> parseSecond

parseDate :: Parser Char Date
parseDate = Date <$> parseYear <*> parseMonth <*> parseDay

parseUtc :: Parser Char Bool
parseUtc = (True <$ symbol 'Z') <<|> pure False


-- Exercise 2
run :: Parser a b -> [a] -> Maybe b
run p xs = case [x | (x, []) <- parse p xs] of 
  [] -> Nothing 
  x : _ -> Just x 


-- Exercise 3
printDateTime :: DateTime -> String
printDateTime (DateTime d t u) =
  printDate d ++ "T" ++ printTime t ++ printUtc u
  where
    printUtc u
      | u = "Z"
      | otherwise = ""

printDate :: Date -> String
printDate (Date y m d) = show (runYear y) ++ padZero (runMonth m) ++ padZero (runDay d)

printTime :: Time -> String
printTime (Time h m s) = padZero (runHour h) ++ padZero (runMinute m) ++ padZero (runSecond s)

padZero :: Int -> String
padZero n
  | n < 10 = "0" ++ show n
  | otherwise = show n  


-- Exercise 4
parsePrint :: [Char] -> Maybe String
parsePrint s = fmap printDateTime (run parseDateTime s)

-- Exercise 5
checkDateTime :: DateTime -> Bool
checkDateTime = undefined
