module ICal.Calendar where

import ICal.DateTime
import ParseLib.Derived

-- Exercise 6
data Calendar = Calendar
  deriving (Eq, Ord, Show)

data Event = Event
  deriving (Eq, Ord, Show)

-- Exercise 7
data Token = Token
  deriving (Eq, Ord, Show)

lexCalendar :: Parser Char [Token]
lexCalendar = undefined

parseCalendar :: Parser Token Calendar
parseCalendar = undefined

parseCalendar' :: String -> Maybe Calendar
parseCalendar' s = run lexCalendar s >>= run parseCalendar

-- Exercise 8
printCalendar :: Calendar -> String
printCalendar = undefined
