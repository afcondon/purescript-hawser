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
  , optional
  , recordOf
  , openRecordOf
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
type FieldDoc = { key :: String, says :: String, meaning :: String, required :: Boolean, schema :: Json }

-- | Fields laid end to end in an OSC packet. `extent` says where they end,
-- | given where they start, or `Nothing` if the packet ends first. `read`
-- | reads them from that start and fails with a tag. `width` is known when
-- | every field is of fixed size.
type OscShape r a =
  { tags :: String
  , width :: Maybe Int
  , toBytes :: r -> Array Int
  , extent :: Int -> Array Int -> Maybe Int
  , read :: Int -> Array Int -> Either String { value :: a, next :: Int }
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
    , osc: shape.osc <#> \osc ->
        { tags: osc.tags
        , width: osc.width
        , toBytes: osc.toBytes
        , extent: osc.extent
        , read: \at packet -> osc.read at packet <#> \got -> { value: f got.value, next: got.next }
        }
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
          , width: (+) <$> one.width <*> two.width
          , toBytes: \record -> one.toBytes record <> two.toBytes record
          , extent: \at packet -> one.extent at packet >>= \next -> two.extent next packet
          , read: \at packet -> do
              function <- one.read at packet
              argument <- two.read function.next packet
              pure { value: function.value argument.value, next: argument.next }
          }
    }

instance Applicative (Shape r) where
  pure value = Shape
    { fields: []
    , wrong: []
    , toJson: const []
    , fromJson: const (Right value)
    , check: const Nothing
    , osc: Just { tags: "", width: Just 0, toBytes: const [], extent: \at _ -> Just at, read: \at _ -> Right { value, next: at } }
    }

-- | One field: its key, how to get it out of the record, what it holds,
-- | and a sentence saying what it means.
field :: forall r a. String -> (r -> a) -> Value a -> String -> Shape r a
field key get (Value value) meaning = Shape
  { fields: [ { key, says: value.says, meaning, required: true, schema: value.schema } ]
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
      , extent: layout.extent
      , read: \at packet -> do
          next <- note "wrong-length" (layout.extent at packet)
          read <- note layout.unreadable (layout.fromBytes (Array.slice at next packet))
          pure { value: read, next }
      }
  }

-- | A field that may be left out. A writer leaves it out when it has
-- | nothing to say; a reader takes an absent field and a `null` alike as
-- | `Nothing`. It has no place in an OSC packet.
optional :: forall r a. String -> (r -> Maybe a) -> Value a -> String -> Shape r (Maybe a)
optional key get (Value value) meaning = Shape
  { fields: [ { key, says: value.says <> ", optional", meaning, required: false, schema: value.schema } ]
  , wrong: [ Tuple key value.wrong ]
  , toJson: \record -> case get record of
      Just present -> [ Tuple key (value.toJson present) ]
      Nothing -> []
  , fromJson: \object -> case Object.lookup key object of
      Nothing -> Right Nothing
      Just json | Json.isNull json -> Right Nothing
      Just json -> do
        read <- note (key <> " is not a " <> value.says) (value.fromJson json)
        case value.check read of
          Just broken -> Left (key <> ": " <> broken.says)
          Nothing -> Right (Just read)
  , check: \record -> get record >>= value.check
  , osc: Nothing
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
  , wrong: [ Json.fromString "x" ]
  , schema: Json.fromObject
      ( Object.fromFoldable
          [ Tuple "type" (Json.fromString "object")
          , Tuple "properties" (Json.fromObject (Object.fromFoldable (shape.fields <#> \described -> Tuple described.key described.schema)))
          , Tuple "required" (Json.fromArray (map (_.key >>> Json.fromString) (Array.filter _.required shape.fields)))
          , Tuple "additionalProperties" (Json.fromBoolean false)
          ]
      )
  }
  where
  keys = map _.key shape.fields

-- | A record that may grow: a JSON object with at least these keys. A
-- | reader takes the fields described and ignores any other, so a writer
-- | can add a field without breaking a reader built before it.
-- |
-- | For a document read across machines that are not updated together.
-- | Where both ends change at once, `recordOf` is the better choice: it
-- | refuses what was not declared, which is how a misspelt key is caught.
openRecordOf :: forall r. String -> Shape r r -> Value r
openRecordOf says (Shape shape) = Value
  { says
  , toJson: shape.toJson >>> Object.fromFoldable >>> Json.fromObject
  , fromJson: Json.toObject >=> (shape.fromJson >>> hush)
  , check: shape.check
  , osc: Nothing
  , wrong: [ Json.fromString "x" ]
  , schema: Json.fromObject
      ( Object.fromFoldable
          [ Tuple "type" (Json.fromString "object")
          , Tuple "properties" (Json.fromObject (Object.fromFoldable (shape.fields <#> \described -> Tuple described.key described.schema)))
          , Tuple "required" (Json.fromArray (map (_.key >>> Json.fromString) (Array.filter _.required shape.fields)))
          , Tuple "additionalProperties" (Json.fromBoolean true)
          ]
      )
  }
