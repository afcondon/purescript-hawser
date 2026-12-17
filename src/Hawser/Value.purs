-- | What one field of a message can hold.
-- |
-- | A `Value a` describes a type `a`: how it is written and read as JSON,
-- | how it is laid out in an OSC packet if it can be, what rules it must
-- | satisfy, and how a document names it. It is plain data
-- | (`Hawser.Description`), and everything Hawser derives for a message is
-- | an interpreter walking it.
module Hawser.Value
  ( module Described
  , Broken
  , int64
  , oneOf
  , such
  , byte
  , bytes
  , finite
  , notNegative
  , within
  , module Interpreted
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.Number as Number
import Data.Tuple (Tuple(..))
import Hawser.Bytes (int64FromBytes, int64ToBytes)
import Hawser.Codec (check, fromText, readJson, readText, toText, writeJson) as Interpreted
import Hawser.Codec (writeJson)
import Hawser.Description (Value, anyJson, arrayOf, boolean, float32, named, nullable, number, string, tableOf, whole) as Described
import Hawser.Description (Limit(..), Value, arrayOf, int64Bits, named, rule, whole)
import Hawser.Description as Description
import Hawser.Says (says) as Interpreted
import Hawser.Schema (schemaOf) as Interpreted

-- | A rule that a value failed: a short tag for programs and a sentence
-- | for people.
type Broken = { tag :: String, says :: String }

-- | A whole number too large for 32 bits, such as a time in microseconds.
-- | In OSC, a signed 64-bit integer (`h`). Held as a `Number`, so it must
-- | be smaller than 2^53 in size.
int64 :: Value Number
int64 = such "not-a-whole-number" "below 2^53 in size" inRange int64Bits
  where
  -- Whole and in range exactly when it survives being written and read.
  inRange value = Number.isFinite value && int64FromBytes (int64ToBytes value) == Just value

-- | One of a closed set of words, standing for the values of a type:
-- |
-- | ```purescript
-- | data Desired = Up | Down
-- |
-- | desired :: Value Desired
-- | desired = oneOf (case _ of
-- |   Up -> "up"
-- |   Down -> "down") [ Up, Down ]
-- | ```
-- |
-- | The `case` is checked by the compiler: every value has a word. The
-- | list is checked by a round-trip test: every value is in it. A reader
-- | refuses any other word. In OSC, a string (`s`); in a schema, an `enum`.
oneOf :: forall a. (a -> String) -> Array a -> Value a
oneOf word values = Description.oneOf { words: map (\value -> Tuple (word value) value) values, word }

-- | Add a rule: a tag, a phrase for the document, and the test.
such :: forall a. String -> String -> (a -> Boolean) -> Value a -> Value a
such tag phrase holds = rule { tag, says: phrase, holds, limits: [] }

byte :: Value Int
byte = named "byte" (rule { tag: "not-a-byte", says: "0 to 255", holds: \value -> value >= 0 && value <= 255, limits: [ Minimum (writeJson whole 0), Maximum (writeJson whole 255) ] } whole)

-- | One byte at least.
bytes :: Value (Array Int)
bytes = named "bytes" (rule { tag: "no-bytes", says: "at least one", holds: not <<< Array.null, limits: [ MinItems 1 ] } (arrayOf byte))

finite :: Value Number -> Value Number
finite = such "non-finite-value" "finite" Number.isFinite

-- | Zero or more. The zero is given, so that this serves any ordered type.
notNegative :: forall a. Ord a => a -> String -> Value a -> Value a
notNegative zero tag value = rule { tag, says: "zero or more", holds: (_ >= zero), limits: [ Minimum (writeJson value zero) ] } value

-- | Within a range, ends included. The phrase for the document is made
-- | from the ends as given.
within :: forall a. Ord a => Show a => String -> a -> a -> Value a -> Value a
within tag low high value =
  rule
    { tag
    , says: show low <> " to " <> show high
    , holds: \candidate -> candidate >= low && candidate <= high
    , limits: [ Minimum (writeJson value low), Maximum (writeJson value high) ]
    }
    value
