

-- Glue code allowing the autotester to inspect the structure of
-- the `Calendar` data type and its dependencies

-- This module contains instances which depend on student's `Calendar` data type.

-- Students might need to modify this file (e.g. add or remove `instances`),
-- if they use different data types for implementing `Calendar`.

module ICalTest.AstTest.Instances where

-- 3rd party libraries
import GHC.Generics

-- System under test
import ICal.Calendar
import ICal.DateTime

-- Other tester modules
import ICalTest.AstTest.Classes

deriving instance Generic Event
deriving instance Generic Calendar

instance (Encode a) => Encode (Maybe a)

instance Encode Calendar

instance Encode DateTime where
  encode = AValue . CalDateTime

instance Encode Event
