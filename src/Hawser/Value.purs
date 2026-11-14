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
  , boolean
  , number
  , whole
  , nullable
  , anyJson
  , schemaOf
  , fromText
  , toText
  , float32
  , int64
  , fixed
  , arrayOf
  , tableOf
  , named
  , such
  , byte
  , bytes
  , finite
  , notNegative
  , within
  ) where

import Prelude

import Data.Argonaut.Core (Json)
import Data.Argonaut.Core as Json
import Data.Argonaut.Parser (jsonParser)
import Data.Array as Array
import Data.Either (hush)
import Data.Foldable (findMap)
import Data.Int as Int
import Data.Maybe (Maybe(..))
import Data.Number as Number
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..), snd)
import Foreign.Object as Object
import Hawser.Bytes (float32FromBytes, float32ToBytes, float64FromBytes, float64ToBytes, int32FromBytes, int32ToBytes, int64FromBytes, int64ToBytes, utf8FromBytes, utf8ToBytes)

-- | A rule that a value failed: a short tag for programs and a sentence
-- | for people.
type Broken = { tag :: String, says :: String }

-- | A value's place in an OSC packet: the type tag character and the bytes.
-- |
-- | `extent` says where the value ends, given where it starts, or `Nothing`
-- | if the packet ends first. `fromBytes` reads the value's own bytes, and
-- | fails when they are not a value this runtime can hold; `unreadable` is
-- | the tag for that. `width` is known for a value of fixed size.
type Layout a =
  { tag :: String
  , width :: Maybe Int
  , toBytes :: a -> Array Int
  , extent :: Int -> Array Int -> Maybe Int
  , fromBytes :: Array Int -> Maybe a
  , unreadable :: String
  }

-- | A value that is always the same number of bytes.
fixed :: forall a. String -> Int -> (a -> Array Int) -> (Array Int -> Maybe a) -> String -> Layout a
fixed tag width toBytes fromBytes unreadable =
  { tag
  , width: Just width
  , toBytes
  , extent: \at packet -> if at + width <= Array.length packet then Just (at + width) else Nothing
  , fromBytes
  , unreadable
  }

-- | An OSC string: UTF-8, a NUL, then NULs to a multiple of four bytes.
stringLayout :: Layout String
stringLayout =
  { tag: "s"
  , width: Nothing
  , toBytes: \text ->
      let
        characters = utf8ToBytes text <> [ 0 ]
      in
        characters <> Array.replicate ((4 - Array.length characters `mod` 4) `mod` 4) 0
  , extent: \at packet -> do
      terminator <- Array.findIndex (_ == 0) (Array.drop at packet)
      let end = at + (terminator + 4) / 4 * 4
      if end <= Array.length packet then Just end else Nothing
  , fromBytes: \padded ->
      let
        characters = Array.takeWhile (_ /= 0) padded
      in
        -- Every byte after the text is a NUL, and the text has none inside.
        if Array.all (_ == 0) (Array.drop (Array.length characters) padded) then utf8FromBytes characters
        else Nothing
  , unreadable: "malformed-string"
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
  -- | The shape as a JSON Schema, for an OpenAPI document. It says the
  -- | type; a rule added with `such` is said in `says`, not here.
  , schema :: Json
  }

schemaOf :: forall a. Value a -> Json
schemaOf (Value value) = value.schema

-- | Read a value from JSON text: its shape and its rules. For a body that
-- | no operation reads for you, such as a declared failure's.
fromText :: forall a. Value a -> String -> Maybe a
fromText (Value value) written = do
  parsed <- hush (jsonParser written)
  read <- value.fromJson parsed
  case value.check read of
    Just _ -> Nothing
    Nothing -> Just read

toText :: forall a. Value a -> a -> String
toText (Value value) = value.toJson >>> Json.stringify

-- | `{"type": "string"}` and the like.
typed :: String -> Json
typed name = Json.fromObject (Object.singleton "type" (Json.fromString name))

-- | A string. In OSC, UTF-8 padded with NULs (`s`).
string :: Value String
string = Value
  { says: "string"
  , toJson: Json.fromString
  , fromJson: Json.toString
  , check: const Nothing
  , osc: Just stringLayout
  , wrong: [ Json.fromNumber 3.0 ]
  , schema: typed "string"
  }

-- | True or false. No OSC layout.
boolean :: Value Boolean
boolean = Value
  { says: "true or false"
  , toJson: Json.fromBoolean
  , fromJson: Json.toBoolean
  , check: const Nothing
  , osc: Nothing
  , wrong: [ Json.fromString "true" ]
  , schema: typed "boolean"
  }

-- | A value or `null`. The field is still there; for one that may be
-- | absent, see `Hawser.Message.optional`.
nullable :: forall a. Value a -> Value (Maybe a)
nullable (Value value) = Value
  { says: value.says <> " or null"
  , toJson: case _ of
      Just present -> value.toJson present
      Nothing -> Json.jsonNull
  , fromJson: \json -> if Json.isNull json then Just Nothing else Just <$> value.fromJson json
  , check: (_ >>= value.check)
  , osc: Nothing
  , wrong: value.wrong
  -- OpenAPI 3.0's way of saying it.
  , schema: case Json.toObject value.schema of
      Just object -> Json.fromObject (Object.insert "nullable" (Json.fromBoolean true) object)
      Nothing -> value.schema
  }

-- | Any JSON at all, passed through unread.
anyJson :: Value Json
anyJson = Value
  { says: "any JSON"
  , toJson: identity
  , fromJson: Just
  , check: const Nothing
  , osc: Nothing
  , wrong: []
  , schema: Json.fromObject Object.empty
  }

-- | A number. In OSC, a binary64 (`d`).
number :: Value Number
number = Value
  { says: "number"
  , toJson: Json.fromNumber
  , fromJson: Json.toNumber
  , check: const Nothing
  , osc: Just (fixed "d" 8 float64ToBytes float64FromBytes "non-finite-value")
  , wrong: [ Json.fromString "3" ]
  , schema: typed "number"
  }

-- | A whole number. In OSC, a signed 32-bit integer (`i`).
whole :: Value Int
whole = Value
  { says: "whole number"
  , toJson: Int.toNumber >>> Json.fromNumber
  , fromJson: Json.toNumber >=> Int.fromNumber
  , check: const Nothing
  , osc: Just (fixed "i" 4 int32ToBytes int32FromBytes "wrong-length")
  , wrong: [ Json.fromNumber 1.5, Json.fromString "1" ]
  , schema: typed "integer"
  }

-- | A number sent as a binary32 in OSC (`f`). What is read back is the
-- | nearest binary32 to what was written.
float32 :: Value Number
float32 = case number of
  Value value -> Value value { osc = Just (fixed "f" 4 float32ToBytes float32FromBytes "non-finite-value") }

-- | A whole number too large for 32 bits, such as a time in microseconds.
-- | In OSC, a signed 64-bit integer (`h`). Held as a `Number`, so it must
-- | be smaller than 2^53 in size.
int64 :: Value Number
int64 = such "not-a-whole-number" "below 2^53 in size" inRange
  ( Value
      { says: "whole number"
      , toJson: Json.fromNumber
      , fromJson: Json.toNumber
      , check: const Nothing
      , osc: Just (fixed "h" 8 int64ToBytes int64FromBytes "out-of-range")
      , wrong: [ Json.fromString "1" ]
      , schema: typed "integer"
      }
  )
  where
  -- Whole and in range exactly when it survives being written and read.
  inRange value = Number.isFinite value && int64FromBytes (int64ToBytes value) == Just value

arrayOf :: forall a. Value a -> Value (Array a)
arrayOf (Value item) = Value
  { says: "array of " <> item.says
  , toJson: map item.toJson >>> Json.fromArray
  , fromJson: Json.toArray >=> traverse item.fromJson
  , check: findMap item.check
  , osc: Nothing
  , wrong: [ Json.fromString "x" ] <> map (Array.singleton >>> Json.fromArray) (Array.take 1 item.wrong)
  , schema: Json.fromObject (Object.fromFoldable [ Tuple "type" (Json.fromString "array"), Tuple "items" item.schema ])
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
  , schema: Json.fromObject (Object.fromFoldable [ Tuple "type" (Json.fromString "object"), Tuple "additionalProperties" item.schema ])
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

-- | Within a range, ends included. The phrase for the document is made
-- | from the ends as given.
within :: forall a. Ord a => Show a => String -> a -> a -> Value a -> Value a
within tag low high = such tag (show low <> " to " <> show high) (\value -> value >= low && value <= high)
