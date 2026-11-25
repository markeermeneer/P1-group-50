
module ICalTest.SafeRun
  ( safeRun
  , parseCalendarSafe'
  , module ICal.Calendar
  )
  where

-- 3rd party libraries
import Data.Functor ((<&>))

-- System under test
import ParseLib.Core (Parser, parse)
import ParseLib.Derived (eof)
import ICal.Calendar
  ( Calendar,
    lexCalendar,
    parseCalendar,
    printCalendar,
  )

-- Other tester modules
import ICalTest.Timeout (timeoutEval)

-- Run a parser with a timeout.
-- Allows the autograder to give feedback even when student's code hangs.
safeRun :: Parser a b -> [a] -> IO (Maybe b)
safeRun parser input = do
  timeoutEval (parse (parser <* eof) input) <&> \case
    Just ((b, _) : _) -> Just b
    _ -> Nothing

-- | Uses student's parse/lexCalendar function but with safeRun
parseCalendarSafe' :: String -> IO (Maybe Calendar)
parseCalendarSafe' s = do
    safeRun lexCalendar s >>= \case
      Nothing -> return Nothing
      Just toks -> safeRun parseCalendar toks
