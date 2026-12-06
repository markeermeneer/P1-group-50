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
  { uid :: String
  , dtstamp :: DateTime
  , dtstart :: DateTime
  , dtend :: DateTime
  , description :: Maybe String
  , summary :: Maybe String
  , location :: Maybe String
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
parseCalendar =
  Calendar
    <$> (parseBeginCalendar *> parseProdId)
    <*> parseVersion
    <*> many parseEvent
    <* parseEndCalendar

-- a seperate parser that parses all event related 
parseEvent :: Parser Token Event
parseEvent =
  Event
    <$> (parseBeginEvent *> parseUid)
    <*> parseDtStamp
    <*> parseDtStart
    <*> parseDtEnd
    <*> option (Just <$> parseDescription) Nothing
    <*> option (Just <$> parseSummary) Nothing
    <*> option (Just <$> parseLocation) Nothing
    <* parseEndEvent

-- here we define parsers with empty results/results we dont want 
parseBeginCalendar :: Parser Token ()
parseBeginCalendar = () <$ satisfy (== TokenBeginCalendar)

parseEndCalendar :: Parser Token ()
parseEndCalendar = () <$ satisfy (== TokenEndCalendar)

parseBeginEvent :: Parser Token ()
parseBeginEvent = () <$ satisfy (== TokenBeginEvent)

parseEndEvent :: Parser Token ()
parseEndEvent = () <$ satisfy (== TokenEndEvent)

-- here we define parsers with String result
parseTextToken :: (Token -> Maybe String) -> Parser Token String
parseTextToken getText = do 
  token <- satisfy (maybe False (const True) . getText) 
  case getText token of 
    Just s -> pure s
    Nothing -> empty

getProdId :: Token -> Maybe String 
getProdId (TokenProdId s) = Just s
getProdId _ = Nothing 

getVersion :: Token -> Maybe String 
getVersion (TokenVersion s) = Just s
getVersion _ = Nothing 

getDescription :: Token -> Maybe String 
getDescription (TokenDescription s) = Just s 
getDescription _ = Nothing 

getSummary :: Token -> Maybe String
getSummary (TokenSummary s) = Just s
getSummary _ = Nothing

getUid :: Token -> Maybe String 
getUid (TokenUid s) = Just s
getUid _ = Nothing 

getLocation :: Token -> Maybe String 
getLocation (TokenLocation s) = Just s 
getLocation _ = Nothing 

parseProdId :: Parser Token String
parseProdId = parseTextToken getProdId

parseVersion :: Parser Token String
parseVersion = parseTextToken getVersion

parseUid :: Parser Token String
parseUid = parseTextToken getUid

parseDescription :: Parser Token String
parseDescription = parseTextToken getDescription

parseSummary :: Parser Token String
parseSummary = parseTextToken getSummary

parseLocation :: Parser Token String
parseLocation = parseTextToken getLocation

-- here we define parsers with DateTime 
parseDateTimeToken :: (Token -> Maybe a) -> Parser Token a
parseDateTimeToken getValue = do
  token <- satisfy (maybe False (const True) . getValue)
  case getValue token of
    Just value -> pure value
    Nothing    -> empty

getDtStamp :: Token -> Maybe DateTime
getDtStamp (TokenDtStamp s) = Just s
getDtStamp _ = Nothing 

getDtStart :: Token -> Maybe DateTime
getDtStart (TokenDtStart s) = Just s
getDtStart _ = Nothing 

getDtEnd :: Token -> Maybe DateTime 
getDtEnd (TokenDtEnd s) = Just s 
getDtEnd _ = Nothing 

parseDtStamp :: Parser Token DateTime
parseDtStamp = parseDateTimeToken getDtStamp

parseDtStart :: Parser Token DateTime
parseDtStart = parseDateTimeToken getDtStart

parseDtEnd :: Parser Token DateTime
parseDtEnd = parseDateTimeToken getDtEnd

parseCalendar' :: String -> Maybe Calendar
parseCalendar' s = run lexCalendar s >>= run parseCalendar

-- Exercise 8
printCalendar :: Calendar -> String
printCalendar = undefined
