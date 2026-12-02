module ICal.Calendar where

import ICal.DateTime
import ParseLib.Derived

-- Exercise 6
data Calendar = Calendar 
  { prodid :: String,
    version :: String, 
    events :: [Event]
  }
  deriving (Eq, Ord, Show)

data Event = Event
  { uid :: String, 
    dtstamp :: DateTime,
    dtstart :: DateTime,
    dtend :: DateTime,
    description :: String,
    summary :: String,
    location :: String
  }
  deriving (Eq, Ord, Show)

-- Exercise 7
data Token
  = TokenBeginCalendar
  | TokenEndCalendar
  | TokenBeginEvent
  | TokenEndEvent
  | TokenProdId String
  | TokenVersion String
  | TokenUid String
  | TokenDtStamp DateTime
  | TokenDtStart DateTime
  | TokenDtEnd DateTime
  | TokenDescription String
  | TokenSummary String
  | TokenLocation String
  deriving (Eq, Ord, Show)

lexCalendar :: Parser Char [Token]
lexCalendar = many lexToken <* eof 

-- we define one lexer that makes a choice between all of our lexer options 
lexToken :: Parser Char Token
lexToken =
  choice
    [ lexBeginCalendar
    , lexEndCalendar
    , lexBeginEvent
    , lexEndEvent
    , lexVersion
    , lexProdId
    , lexUid
    , lexDtStamp
    , lexDtStart
    , lexDtEnd
    , lexDescription
    , lexSummary
    , lexLocation
    ]

-- here we define lexers with no input or hardcoded input
lexAbstract :: String -> Token -> Parser Char Token
lexAbstract input result = result <$ token input 

lexBeginCalendar :: Parser Char Token
lexBeginCalendar = lexAbstract "BEGIN:VCALENDAR\r\n" TokenBeginCalendar

lexEndCalendar :: Parser Char Token
lexEndCalendar = lexAbstract "END:VCALENDAR\r\n" TokenEndCalendar

lexBeginEvent :: Parser Char Token
lexBeginEvent = lexAbstract "BEGIN:VEVENT\r\n" TokenBeginEvent

lexEndEvent :: Parser Char Token
lexEndEvent = lexAbstract "END:VEVENT\r\n" TokenEndEvent

lexVersion :: Parser Char Token
lexVersion = lexAbstract "VERSION:2.0\r\n" (TokenVersion "2.0")

-- here we define all lexers that take text input 
lexTextGeneral :: String -> (String -> Token) -> Parser Char Token
lexTextGeneral prefix constructor = constructor <$> (token prefix *> greedy (satisfy (/= '\r')) <* token "\r\n")

lexProdId :: Parser Char Token
lexProdId = lexTextGeneral "PRODID:" TokenProdId

lexUid :: Parser Char Token
lexUid = lexTextGeneral "UID:" TokenUid

lexDescription :: Parser Char Token
lexDescription = lexTextGeneral "DESCRIPTION:" TokenDescription

lexSummary :: Parser Char Token
lexSummary = lexTextGeneral "SUMMARY:" TokenSummary

lexLocation :: Parser Char Token
lexLocation = lexTextGeneral "LOCATION:" TokenLocation

-- here we define lexers with DateTime input 
lexDateTimeGeneral :: String -> (DateTime -> Token) -> Parser Char Token
lexDateTimeGeneral prefix constructor = constructor <$> (token prefix *> parseDateTime <* token "\r\n")

lexDtStamp :: Parser Char Token
lexDtStamp = lexDateTimeGeneral "DTSTAMP:" TokenDtStamp

lexDtStart :: Parser Char Token
lexDtStart = lexDateTimeGeneral "DTSTART:" TokenDtStart

lexDtEnd :: Parser Char Token
lexDtEnd = lexDateTimeGeneral "DTEND:" TokenDtEnd

parseCalendar :: Parser Token Calendar
parseCalendar = undefined

parseCalendar' :: String -> Maybe Calendar
parseCalendar' s = run lexCalendar s >>= run parseCalendar

-- Exercise 8
printCalendar :: Calendar -> String
printCalendar = undefined
