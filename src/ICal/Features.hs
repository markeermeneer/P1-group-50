module ICal.Features where

import ICal.DateTime
import ICal.Calendar


-- Exercise 9
countEvents :: Calendar -> Int
countEvents = length . events

findEvents :: DateTime -> Calendar -> [Event]
findEvents target calendar = filter isHappeningNow (events calendar)
  where
    targetKey = dateTimeKey target
    isHappeningNow event = dateTimeKey (dtstart event) <= targetKey
        && targetKey < dateTimeKey (dtend event)

checkOverlapping :: Calendar -> Bool
checkOverlapping calendar = hasOverlap (events calendar)
  where
    hasOverlap [] = False
    hasOverlap (event : rest) = any (overlaps event) rest || hasOverlap rest

    overlaps first second = dateTimeKey (dtstart first) < dateTimeKey (dtend second)
        && dateTimeKey (dtstart second) < dateTimeKey (dtend first)

timeSpent :: String -> Calendar -> Int
timeSpent wantedSummary calendar =
  sum [(secondsSince (dtend event) - secondsSince (dtstart event)) `div` 60
    | event <- events calendar , summary event == Just wantedSummary]

dateTimeKey :: DateTime -> (Date, Time)
dateTimeKey value = (date value, time value)

secondsSince :: DateTime -> Int
secondsSince value =
  let d = date value
      t = time value
  in daysSince (year d) (month d) (day d) * 86400
       + runHour (hour t) * 3600
       + runMinute (minute t) * 60
       + runSecond (second t)

daysSince :: Year -> Month -> Day -> Int
daysSince wrappedYear wrappedMonth wrappedDay =
  let y = runYear wrappedYear
      m = runMonth wrappedMonth
      d = runDay wrappedDay
      previousYear = y - 1
      daysBeforeYear = 365 * previousYear + previousYear `div` 4 
        - previousYear `div` 100 + previousYear `div` 400
      monthLengths
        | isLeapYear y = [31, 29, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31]
        | otherwise = [31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31]
  in daysBeforeYear + sum (take (m - 1) monthLengths) + d - 1

isLeapYear :: Int -> Bool
isLeapYear y = y `mod` 400 == 0 || (y `mod` 4 == 0 && y `mod` 100 /= 0)
