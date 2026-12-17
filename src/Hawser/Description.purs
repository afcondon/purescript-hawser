-- | The description itself, for writing an interpreter.
-- |
-- | A taker describes a wire with `Hawser.Value` and `Hawser.Message` and
-- | never needs this module. It is here for whoever wants something new out
-- | of descriptions that already exist: another format, another kind of
-- | document, a generator.
-- |
-- | ## The encoding
-- |
-- | A `Value a` is the one thing every interpreter is given: a function
-- | from an `Interpreter f` to an `f a`. An interpreter is a record with one
-- | entry per kind of value (`string`, `arrayOf`, `record`, ...), and `f` is
-- | whatever it makes: `Const String` for a document's phrase,
-- | `a -> Json` for an encoder, `Json -> Either Refusal a` for a decoder.
-- | `interpret` hands the record to the value, which calls the entries it
-- | was built from. This is the "final" encoding of a description: the same
-- | walk a GADT would allow, with no GADT, no type witnesses and no
-- | `unsafeCoerce`, so it compiles the same way on JavaScript and on the
-- | BEAM.
-- |
-- | The fields of a record are a `Shape r a`: a free applicative over
-- | fields. `runShape` interprets it in any `Applicative`, given a
-- | `FieldInterpreter` that says what one field becomes. An encoder runs it
-- | in `Const` (each field's getter, written in order); a decoder in a
-- | reader of `Either`; a document in `Const (Array _)`.
-- |
-- | ## Writing an interpreter
-- |
-- | Count the fields a value holds, records within records included:
-- |
-- | ```purescript
-- | newtype Count :: Type -> Type
-- | newtype Count a = Count Int
-- |
-- | counting :: Interpreter Count
-- | counting =
-- |   { string: Count 0, boolean: Count 0, number: Count 0, float32: Count 0
-- |   , int64: Count 0, whole: Count 0, anyJson: Count 0
-- |   , oneOf: \_ -> Count 0
-- |   , nullable: \(Count n) -> Count n
-- |   , arrayOf: \(Count n) -> Count n
-- |   , tableOf: \(Count n) -> Count n
-- |   , named: \_ (Count n) -> Count n
-- |   , rule: \_ (Count n) -> Count n
-- |   , record: \described -> Count (unwrap (runShape fields described.shape))
-- |   }
-- |   where
-- |   fields :: forall r. FieldInterpreter r (Const (Additive Int))
-- |   fields =
-- |     { required: \f -> Const (Additive (1 + count f.value))
-- |     , optional: \f -> Const (Additive (1 + count f.value))
-- |     , defaulted: \f -> Const (Additive (1 + count f.value))
-- |     }
-- |   count :: forall a. Value a -> Int
-- |   count value = case interpret counting value of Count n -> n
-- | ```
-- |
-- | Every interpreter in Hawser is written this way: `Hawser.Codec`,
-- | `Hawser.Schema`, `Hawser.Says`, the OSC layout in `Hawser.Osc`, and
-- | `Hawser.Evolution`'s comparison.
-- |
-- | An `Interpreter` must have an entry for every kind of value, so a kind
-- | added to Hawser is a change every interpreter has to follow. That is
-- | the price of being able to walk a description at all.
module Hawser.Description
  ( Value
  , Interpreter
  , interpret
  , Rule
  , Limit(..)
  , Words
  , Openness(..)
  , RecordOf
  , Shape
  , FieldInterpreter
  , Field
  , Optional
  , Defaulted
  , runShape
  , Message
  , message
  , messageName
  , messageMeaning
  , messageShape
  -- Every kind of value
  , string
  , boolean
  , number
  , float32
  , int64Bits
  , whole
  , anyJson
  , oneOf
  , nullable
  , arrayOf
  , tableOf
  , named
  , rule
  , record
  -- Every kind of field
  , field
  , optional
  , defaulted
  ) where

import Prelude

import Data.Argonaut.Core (Json)
import Data.Maybe (Maybe)
import Data.Tuple (Tuple)

-- | A value of type `a`, described: walked by an `Interpreter`.
newtype Value a = Value (forall f. Interpreter f -> f a)

-- | What an interpreter makes of each kind of value. One entry per kind;
-- | the compound kinds are given what the interpreter made of what they
-- | hold.
type Interpreter f =
  { -- | Text. JSON string; OSC `s`.
    string :: f String
  , boolean :: f Boolean
  -- | A binary64. JSON number; OSC `d`.
  , number :: f Number
  -- | A number sent as a binary32 in OSC (`f`); a JSON number.
  , float32 :: f Number
  -- | A whole number held as a `Number`, sent as a signed 64-bit integer in
  -- | OSC (`h`); a JSON number. Exact below 2^53 in size; the rule that
  -- | says so is a `rule` around this, not part of it.
  , int64 :: f Number
  -- | A whole number. JSON number; OSC `i`.
  , whole :: f Int
  -- | Any JSON, passed through.
  , anyJson :: f Json
  -- | One of a closed set of words.
  , oneOf :: forall a. Words a -> f a
  -- | A value or `null`.
  , nullable :: forall a. f a -> f (Maybe a)
  , arrayOf :: forall a. f a -> f (Array a)
  -- | A JSON object used as a table from names to values, in order.
  , tableOf :: forall a. f a -> f (Array (Tuple String a))
  -- | The same value under the name a reader will recognise.
  , named :: forall a. String -> f a -> f a
  -- | A rule the value must satisfy.
  , rule :: forall a. Rule a -> f a -> f a
  -- | A record, given its fields as a `Shape` to run.
  , record :: forall r. RecordOf r -> f r
  }

interpret :: forall f a. Interpreter f -> Value a -> f a
interpret interpreter (Value walk) = walk interpreter

-- | A rule: a tag for programs, a phrase for people, the test, and what a
-- | schema can say of it.
type Rule a =
  { tag :: String
  , says :: String
  , holds :: a -> Boolean
  , limits :: Array Limit
  }

-- | What a rule says that a JSON Schema can also say. A bound is JSON,
-- | written with the value's own encoder.
data Limit
  = Minimum Json
  | Maximum Json
  | MinItems Int

-- | A closed set of words: each word with the value it stands for, and the
-- | word for each value. `word` is total, so the compiler checks that every
-- | value has one; that `words` lists every value is checked by a
-- | round-trip test.
type Words a = { words :: Array (Tuple String a), word :: a -> String }

-- | Whether a record refuses fields it was not told of (`Closed`) or
-- | ignores them (`Open`).
data Openness = Closed | Open

derive instance Eq Openness

type RecordOf r = { says :: String, openness :: Openness, shape :: Shape r r }

-- | Some of the fields of a record `r`, yielding an `a` when read. A whole
-- | record is a `Shape r r`.
newtype Shape r a = Shape (forall g. Applicative g => FieldInterpreter r g -> g a)

instance Functor (Shape r) where
  map f (Shape run) = Shape \fields -> map f (run fields)

instance Apply (Shape r) where
  apply (Shape first) (Shape second) = Shape \fields -> apply (first fields) (second fields)

instance Applicative (Shape r) where
  pure value = Shape \_ -> pure value

-- | What an interpreter makes of each kind of field, in an applicative `g`.
type FieldInterpreter r g =
  { required :: forall a. Field r a -> g a
  , optional :: forall a. Optional r a -> g (Maybe a)
  , defaulted :: forall a. Defaulted r a -> g a
  }

-- | A field that must be there.
type Field r a = { key :: String, meaning :: String, get :: r -> a, value :: Value a }

-- | A field that may be left out: read as `Nothing` when absent or `null`.
type Optional r a = { key :: String, meaning :: String, get :: r -> Maybe a, value :: Value a }

-- | A field that may be left out, read as `default` when absent. Always
-- | written.
type Defaulted r a = { key :: String, meaning :: String, get :: r -> a, value :: Value a, default :: a }

-- | Interpret every field, in the order described.
runShape :: forall r g a. Applicative g => FieldInterpreter r g -> Shape r a -> g a
runShape fields (Shape run) = run fields

-- | A message: a name, a sentence, and the fields of a record.
newtype Message r = Message { name :: String, meaning :: String, shape :: Shape r r }

message :: forall r. String -> String -> Shape r r -> Message r
message name meaning shape = Message { name, meaning, shape }

messageName :: forall r. Message r -> String
messageName (Message described) = described.name

messageMeaning :: forall r. Message r -> String
messageMeaning (Message described) = described.meaning

messageShape :: forall r. Message r -> Shape r r
messageShape (Message described) = described.shape

-- ── Every kind of value ────────────────────────────────────────────────────

string :: Value String
string = Value _.string

boolean :: Value Boolean
boolean = Value _.boolean

number :: Value Number
number = Value _.number

float32 :: Value Number
float32 = Value _.float32

-- | The bare 64-bit integer, without its rule. `Hawser.Value.int64` is this
-- | with the rule that keeps it exact.
int64Bits :: Value Number
int64Bits = Value _.int64

whole :: Value Int
whole = Value _.whole

anyJson :: Value Json
anyJson = Value _.anyJson

oneOf :: forall a. Words a -> Value a
oneOf words = Value \interpreter -> interpreter.oneOf words

nullable :: forall a. Value a -> Value (Maybe a)
nullable inner = Value \interpreter -> interpreter.nullable (interpret interpreter inner)

arrayOf :: forall a. Value a -> Value (Array a)
arrayOf item = Value \interpreter -> interpreter.arrayOf (interpret interpreter item)

tableOf :: forall a. Value a -> Value (Array (Tuple String a))
tableOf item = Value \interpreter -> interpreter.tableOf (interpret interpreter item)

named :: forall a. String -> Value a -> Value a
named says inner = Value \interpreter -> interpreter.named says (interpret interpreter inner)

rule :: forall a. Rule a -> Value a -> Value a
rule described inner = Value \interpreter -> interpreter.rule described (interpret interpreter inner)

record :: forall r. Openness -> String -> Shape r r -> Value r
record openness says shape = Value \interpreter -> interpreter.record { says, openness, shape }

-- ── Every kind of field ────────────────────────────────────────────────────

field :: forall r a. String -> (r -> a) -> Value a -> String -> Shape r a
field key get value meaning = Shape \fields -> fields.required { key, meaning, get, value }

optional :: forall r a. String -> (r -> Maybe a) -> Value a -> String -> Shape r (Maybe a)
optional key get value meaning = Shape \fields -> fields.optional { key, meaning, get, value }

defaulted :: forall r a. String -> (r -> a) -> Value a -> a -> String -> Shape r a
defaulted key get value default meaning = Shape \fields -> fields.defaulted { key, meaning, get, value, default }
