-- | A message: a name and a list of typed fields.
-- |
-- | The fields of a record `r` are described with an applicative, one
-- | `field` per key:
-- |
-- | ```purescript
-- | wanted :: Message { port :: String, by :: String }
-- | wanted = message "wanted" "To a holder: `by` wants the name." $
-- |   { port: _, by: _ }
-- |     <$> field "port" _.port name "the name wanted"
-- |     <*> field "by" _.by string "who wants it"
-- | ```
-- |
-- | That one value is walked by each transport (`Hawser.Json`,
-- | `Hawser.Osc`) and by `Hawser.Document`. A sum type over several
-- | messages is written by hand, so its constructors stay ordinary
-- | PureScript that the compiler checks.
module Hawser.Message
  ( Message(..)
  , Shape(..)
  , FieldDoc
  , OscShape
  , message
  , field
  , recordOf
  ) where

import Prelude

import Data.Argonaut.Core (Json)
import Data.Argonaut.Core as Json
import Data.Array as Array
import Data.Either (Either(..), hush, note)
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Foreign.Object (Object)
import Foreign.Object as Object
import Hawser.Value (Broken, Value(..))

-- | One field, as a document needs it.
type FieldDoc = { key :: String, says :: String, meaning :: String }

-- | Fields laid end to end in an OSC packet. `fromBytes` is given the
-- | offset of its first byte and fails with a tag.
type OscShape r a =
  { tags :: String
  , width :: Int
  , toBytes :: r -> Array Int
  , fromBytes :: Int -> Array Int -> Either String a
  }

-- | Some of the fields of a record `r`, yielding an `a` when read. A whole
-- | record is a `Shape r r`.
newtype Shape r a = Shape
  { fields :: Array FieldDoc
  -- | Per key, JSON that is not that field's type.
  , wrong :: Array (Tuple String (Array Json))
  , toJson :: r -> Array (Tuple String Json)
  , fromJson :: Object Json -> Either String a
  -- | The first rule broken, in field order.
  , check :: r -> Maybe Broken
  -- | `Nothing` once any field has no fixed OSC layout.
  , osc :: Maybe (OscShape r a)
  }

instance Functor (Shape r) where
  map f (Shape shape) = Shape
    { fields: shape.fields
    , wrong: shape.wrong
    , toJson: shape.toJson
    , fromJson: shape.fromJson >>> map f
    , check: shape.check
    , osc: shape.osc <#> \osc -> osc { fromBytes = \at packet -> f <$> osc.fromBytes at packet }
    }

instance Apply (Shape r) where
  apply (Shape first) (Shape second) = Shape
    { fields: first.fields <> second.fields
    , wrong: first.wrong <> second.wrong
    , toJson: \record -> first.toJson record <> second.toJson record
    , fromJson: \object -> first.fromJson object <*> second.fromJson object
    , check: \record -> case first.check record of
        Just broken -> Just broken
        Nothing -> second.check record
    , osc: ado
        one <- first.osc
        two <- second.osc
        in
          { tags: one.tags <> two.tags
          , width: one.width + two.width
          , toBytes: \record -> one.toBytes record <> two.toBytes record
          , fromBytes: \at packet -> one.fromBytes at packet <*> two.fromBytes (at + one.width) packet
          }
    }

instance Applicative (Shape r) where
  pure value = Shape
    { fields: []
    , wrong: []
    , toJson: const []
    , fromJson: const (Right value)
    , check: const Nothing
    , osc: Just { tags: "", width: 0, toBytes: const [], fromBytes: \_ _ -> Right value }
    }

-- | One field: its key, how to get it out of the record, what it holds,
-- | and a sentence saying what it means.
field :: forall r a. String -> (r -> a) -> Value a -> String -> Shape r a
field key get (Value value) meaning = Shape
  { fields: [ { key, says: value.says, meaning } ]
  , wrong: [ Tuple key value.wrong ]
  , toJson: \record -> [ Tuple key (value.toJson (get record)) ]
  , fromJson: \object -> do
      json <- note ("no " <> key) (Object.lookup key object)
      read <- note (key <> " is not a " <> value.says) (value.fromJson json)
      case value.check read of
        Just broken -> Left (key <> ": " <> broken.says)
        Nothing -> Right read
  , check: get >>> value.check
  , osc: value.osc <#> \layout ->
      { tags: layout.tag
      , width: layout.width
      , toBytes: get >>> layout.toBytes
      , fromBytes: \at packet -> note layout.unreadable (layout.fromBytes (Array.slice at (at + layout.width) packet))
      }
  }

newtype Message r = Message
  { name :: String
  , meaning :: String
  , shape :: Shape r r
  }

message :: forall r. String -> String -> Shape r r -> Message r
message name meaning shape = Message { name, meaning, shape }

-- | A record as the value of a field: a JSON object with exactly these
-- | keys. `says` is how a document names it.
recordOf :: forall r. String -> Shape r r -> Value r
recordOf says (Shape shape) = Value
  { says
  , toJson: shape.toJson >>> Object.fromFoldable >>> Json.fromObject
  , fromJson: Json.toObject >=> \object ->
      if Array.all (\key -> Array.elem key keys) (Object.keys object) then hush (shape.fromJson object)
      else Nothing
  , check: shape.check
  , osc: Nothing
  , wrong: [ Json.fromString "x", Json.fromObject Object.empty ]
  }
  where
  keys = map _.key shape.fields
