-- | What one field of a message can hold.
-- |
-- | A `Value a` is plain data about a type `a`: how it is written and read
-- | as JSON, how it is laid out in an OSC packet if it can be, what rule it
-- | must satisfy, and how to say all that in a document. Everything Hawser
-- | derives for a message is assembled from these.
module Hawser.Value
  ( Value(..)
  , Broken
  , Layout
  , string
  , number
  , whole
  , arrayOf
  , tableOf
  , named
  , such
  , byte
  , bytes
  , finite
  , notNegative
  ) where

import Prelude

import Data.Argonaut.Core (Json)
import Data.Argonaut.Core as Json
import Data.Array as Array
import Data.Foldable (findMap)
import Data.Int as Int
import Data.Maybe (Maybe(..))
import Data.Number as Number
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..), snd)
import Foreign.Object as Object
import Hawser.Bytes (float64FromBytes, float64ToBytes, int32FromBytes, int32ToBytes)

-- | A rule that a value failed: a short tag for programs and a sentence
-- | for people.
type Broken = { tag :: String, says :: String }

-- | A fixed place in an OSC packet: the type tag character, how many bytes,
-- | and the bytes themselves. Reading fails with a tag when the bytes are
-- | not a value this runtime can hold.
type Layout a =
  { tag :: String
  , width :: Int
  , toBytes :: a -> Array Int
  , fromBytes :: Array Int -> Maybe a
  , unreadable :: String
  }

newtype Value a = Value
  { -- | For a document: "string", "bytes", "number, zero or more".
    says :: String
  , toJson :: a -> Json
  -- | The shape only. Rules are `check`'s business.
  , fromJson :: Json -> Maybe a
  -- | The first rule this value breaks, if any.
  , check :: a -> Maybe Broken
  -- | `Nothing` for a type with no fixed OSC layout.
  , osc :: Maybe (Layout a)
  -- | JSON that is not this type, for making cases a reader must refuse.
  , wrong :: Array Json
  }

string :: Value String
string = Value
  { says: "string"
  , toJson: Json.fromString
  , fromJson: Json.toString
  , check: const Nothing
  , osc: Nothing
  , wrong: [ Json.fromNumber 3.0 ]
  }

-- | A number. In OSC, a binary64 (`d`).
number :: Value Number
number = Value
  { says: "number"
  , toJson: Json.fromNumber
  , fromJson: Json.toNumber
  , check: const Nothing
  , osc: Just
      { tag: "d"
      , width: 8
      , toBytes: float64ToBytes
      , fromBytes: float64FromBytes
      , unreadable: "non-finite-value"
      }
  , wrong: [ Json.fromString "3" ]
  }

-- | A whole number. In OSC, a signed 32-bit integer (`i`).
whole :: Value Int
whole = Value
  { says: "whole number"
  , toJson: Int.toNumber >>> Json.fromNumber
  , fromJson: Json.toNumber >=> Int.fromNumber
  , check: const Nothing
  , osc: Just
      { tag: "i"
      , width: 4
      , toBytes: int32ToBytes
      , fromBytes: int32FromBytes
      , unreadable: "wrong-length"
      }
  , wrong: [ Json.fromNumber 1.5, Json.fromString "1" ]
  }

arrayOf :: forall a. Value a -> Value (Array a)
arrayOf (Value item) = Value
  { says: "array of " <> item.says
  , toJson: map item.toJson >>> Json.fromArray
  , fromJson: Json.toArray >=> traverse item.fromJson
  , check: findMap item.check
  , osc: Nothing
  , wrong: [ Json.fromString "x" ] <> map (Array.singleton >>> Json.fromArray) (Array.take 1 item.wrong)
  }

-- | A JSON object used as a table from names to values, in the order given.
tableOf :: forall a. Value a -> Value (Array (Tuple String a))
tableOf (Value item) = Value
  { says: "table of " <> item.says
  , toJson: map (map item.toJson) >>> Object.fromFoldable >>> Json.fromObject
  , fromJson: Json.toObject >=> \entries ->
      traverse (\(Tuple key value) -> Tuple key <$> item.fromJson value) (Object.toUnfoldable entries)
  , check: findMap (snd >>> item.check)
  , osc: Nothing
  , wrong: [ Json.fromString "x" ]
      <> map (\bad -> Json.fromObject (Object.singleton "k" bad)) (Array.take 1 item.wrong)
  }

-- | The same value under a name a reader will recognise.
named :: forall a. String -> Value a -> Value a
named says (Value value) = Value value { says = says }

-- | Add a rule: a tag, a phrase for the document, and the test.
such :: forall a. String -> String -> (a -> Boolean) -> Value a -> Value a
such tag says holds (Value value) = Value value
  { says = value.says <> ", " <> says
  , check = \candidate -> case value.check candidate of
      Just broken -> Just broken
      Nothing -> if holds candidate then Nothing else Just { tag, says }
  }

byte :: Value Int
byte = named "byte" (such "not-a-byte" "0 to 255" (\value -> value >= 0 && value <= 255) whole)

-- | One byte at least.
bytes :: Value (Array Int)
bytes = named "bytes" (such "no-bytes" "at least one" (not <<< Array.null) (arrayOf byte))

finite :: Value Number -> Value Number
finite = such "non-finite-value" "finite" Number.isFinite

notNegative :: forall a. Ord a => a -> String -> Value a -> Value a
notNegative zero tag = such tag "zero or more" (_ >= zero)
