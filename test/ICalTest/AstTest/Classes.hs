
{-# LANGUAGE DefaultSignatures #-}
-- Glue code allowing the autotester to inspect the structure of
-- the `Calendar` data type and its dependencies

-- This file contains some boilerplate code, which does not depend on student data types (except `DateTime`).
-- Students shouldn't need to modify this file.

module ICalTest.AstTest.Classes where

-- 3rd party libraries
import GHC.Generics

-- System under test
import ICal.DateTime

data CalValue
  = CalText String
  | CalDateTime DateTime
  deriving (Show)

data GenericCalAST
  = AProduct GenericCalAST GenericCalAST
  | ASum (Either GenericCalAST GenericCalAST)
  | AEmpty
  | AValue CalValue
  | -- | ValList [ASTStructure]
    ACustom GenericCalAST
  deriving (Show)

class Encode' f where
  encode' :: f p -> GenericCalAST

instance Encode' V1 where
  encode' x = case x of {}

instance Encode' U1 where
  encode' U1 = AEmpty

instance (Encode' f, Encode' g) => Encode' (f :+: g) where
  encode' (L1 x) = ASum $ Left $ encode' x
  encode' (R1 x) = ASum $ Right $ encode' x

instance (Encode' f, Encode' g) => Encode' (f :*: g) where
  encode' (x :*: y) = AProduct (encode' x) (encode' y)

instance (Encode c) => Encode' (K1 i c) where
  encode' (K1 x) = encode x

instance (Encode' f) => Encode' (M1 i t f) where
  encode' (M1 x) = encode' x

class Encode a where
  encode :: a -> GenericCalAST
  default encode :: (Generic a, Encode' (Rep a)) => a -> GenericCalAST
  encode x = encode' (from x)

instance {-# OVERLAPPING #-} Encode String where
  encode = AValue . CalText

instance {-# OVERLAPPABLE #-} (Encode a) => Encode [a] where
  -- encode v = ValList (map encode v)
  encode [] = AEmpty
  encode (x : xs) = AProduct (encode x) (encode xs)
