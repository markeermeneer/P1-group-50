module ICalTest.Timeout where

-- 3rd party libraries
import System.Timeout (timeout)
import Data.Maybe (isJust)
import Control.Exception (evaluate)


timeoutSeconds = 5
timeoutMicroseconds = timeoutSeconds * 1000 * 1000

timeoutEval :: a -> IO (Maybe a)
timeoutEval = timeout timeoutMicroseconds . evaluate

