-- | What the description as data makes possible: refusals that say where,
-- | interpreters written outside the core, words and defaults, schemas, the
-- | comparison of two versions, and the round-trip law over the corpus.
module Test.Described (failures) where

import Prelude

import Data.Bifunctor (lmap)
import Data.Argonaut.Core as Json
import Data.Array as Array
import Data.Const (Const(..))
import Data.Either (Either(..), isLeft)
import Data.Maybe (Maybe(..))
import Data.Monoid.Additive (Additive(..))
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Hawser.Codec (check, readJson, readText, writeJson)
import Hawser.Description (FieldInterpreter, Interpreter, interpret, runShape)
import Hawser.Document as Document
import Hawser.Evolution (Change(..), printIncompatibility, unreadable, unreadableValue)
import Hawser.Json as J
import Hawser.Message (Message, field, fieldsOf, message, messageShape, openRecordOf, optional, optionalOr, recordOf)
import Hawser.Osc as O
import Hawser.Refusal (Reason(..), Refusal(..), Step(..), printRefusal, refusalTag)
import Hawser.Schema as Schema
import Hawser.Value (Value, byte, nullable, number, oneOf, string, tableOf, toText, whole, within)
import Test.Golden (Sample(..), everything, example, nested, note, noteExample, samples)

data Desired = Up | Down | Parked

derive instance Eq Desired

desired :: Value Desired
desired = oneOf
  ( case _ of
      Up -> "up"
      Down -> "down"
      Parked -> "parked"
  )
  [ Up, Down, Parked ]

type Group = { name :: String, desired :: Desired, retries :: Int }

group :: Message Group
group = message "/group" "A group and what is wanted of it." $
  { name: _, desired: _, retries: _ }
    <$> field "name" _.name string "the group"
    <*> field "desired" _.desired desired "up, down or parked"
    <*> field "retries" _.retries (within "too-many" 0 9 whole) "how many tries"

type Defaults = { name :: String, retries :: Int }

defaults :: Message Defaults
defaults = message "defaults" "A field with a default." $
  { name: _, retries: _ }
    <$> field "name" _.name string "the name"
    <*> optionalOr "retries" _.retries whole 3 "how many tries; 3 if not said"

-- | The interpreter in `Hawser.Description`'s documentation, as written
-- | there: how many fields a value holds, records within records included.
newtype Count :: Type -> Type
newtype Count a = Count Int

counting :: Interpreter Count
counting =
  { string: Count 0
  , boolean: Count 0
  , number: Count 0
  , float32: Count 0
  , int64: Count 0
  , whole: Count 0
  , anyJson: Count 0
  , oneOf: \_ -> Count 0
  , nullable: \(Count n) -> Count n
  , arrayOf: \(Count n) -> Count n
  , tableOf: \(Count n) -> Count n
  , named: \_ (Count n) -> Count n
  , rule: \_ (Count n) -> Count n
  , record: \described -> Count (unwrap (unwrap (runShape fields described.shape)))
  }
  where
  fields :: forall r. FieldInterpreter r (Const (Additive Int))
  fields =
    { required: \f -> Const (Additive (1 + count f.value))
    , optional: \f -> Const (Additive (1 + count f.value))
    , defaulted: \f -> Const (Additive (1 + count f.value))
    }

count :: forall a. Value a -> Int
count value = case interpret counting value of
  Count n -> n

failures :: Array String
failures =
  -- Refusals say where
  expect "a rule broken deep inside"
    (readText nested "{\"outer\":{\"a\":[{\"inner\":10}]}}" == Left (Refusal [ Key "outer", Key "a", Index 0, Key "inner" ] (Breaks { tag: "big", says: "0 to 9" })))
    <> expect "printed"
      (lmap printRefusal (readText nested "{\"outer\":{\"a\":[{\"inner\":10}]}}") == Left "outer.a[0].inner: big (0 to 9)")
    <> expect "an undeclared field deep inside"
      (readText nested "{\"outer\":{\"a\":[{\"inner\":1},{\"x\":2}]}}" == Left (Refusal [ Key "outer", Key "a", Index 1, Key "x" ] Undeclared))
    <> expect "a value of another type says what was expected"
      (readText nested "{\"outer\":[]}" == Left (Refusal [ Key "outer" ] (Expected "table of array of inner")))
    <> expect "a missing field" (lmap printRefusal (readText nested "{}") == Left "outer: missing")
    <> expect "not JSON" (lmap refusalTag (readText nested "nonsense") == Left "not-json")
    <> expect "a key that is not a name is quoted"
      (lmap printRefusal (readText (tableOf byte) "{\"a b\":256}") == Left "[\"a b\"]: not-a-byte (0 to 255)")
    <> expect "a named value is expected by its name" (readText byte "\"x\"" == Left (Refusal [] (Expected "byte")))
    <> expect "a frame says which field"
      ( J.decode "t" [ J.kind everything identity ] "{\"t\":\"everything\",\"label\":\"a\",\"delay\":1.5,\"count\":3,\"data\":[176,3,64],\"ports\":[{\"name\":\"loop\"}],\"holders\":{\"sink\":2},\"maybe\":null,\"anything\":[1],\"flag\":true}"
          == Left (J.Malformed "everything" (Refusal [ Key "ports", Index 0, Key "id" ] Missing))
      )
    <> expect "a frame's undeclared field" (J.decode "t" [ J.kind group identity ] "{\"t\":\"/group\",\"name\":\"a\",\"desired\":\"up\",\"retries\":1,\"x\":1}" == Left (J.Malformed "/group" (Refusal [ Key "x" ] Undeclared)))
    <> expect "check says where a rule is broken" (check (tableOf byte) [ Tuple "a" 1, Tuple "b" 300 ] == Just (Refusal [ Key "b" ] (Breaks { tag: "not-a-byte", says: "0 to 255" })))
    -- OSC: the refusal behind the tag
    <> expect "OSC: which field broke a rule"
      (O.explain note (O.encodeUnchecked note noteExample { pitch = 200 }) == Just (Refusal [ Key "pitch" ] (Breaks { tag: "not-seven-bit", says: "0 to 127" })))
    <> expect "OSC: which field could not be read"
      (O.explain note (O.header note <> [ 73, 0, 1, 0 ] <> Array.drop (Array.length (O.header note) + 12) notePacket) == Just (Refusal [ Key "port" ] (Unreadable "malformed-string")))
    <> expect "OSC: the packet itself" (O.explain note (O.header note) == Just (Refusal [] (Misframed "wrong-length")))
    <> expect "OSC: nothing to explain in an accepted packet" (O.explain note notePacket == Nothing)
    <> Array.concatMap
      (\testCase -> expect ("OSC: explain gives decode's tag, " <> testCase.name) (map refusalTag (O.explain note testCase.bytes) == O.refusalOf (O.decode note testCase.bytes)))
      (O.mechanical note noteExample <> map (\bytes' -> { name: "pitch", bytes: bytes', expect: "", why: "" }) [ O.encodeUnchecked note noteExample { pitch = 200, velocity = 300 } ])
    -- Words
    <> expect "a word is written as itself" (toText desired Parked == "\"parked\"")
    <> expect "an unknown word is refused" (readText desired "\"sideways\"" == Left (Refusal [] (Expected "`up`, `down` or `parked`")))
    <> expect "a word in a frame" (J.decode "t" [ J.kind group identity ] "{\"t\":\"/group\",\"name\":\"a\",\"desired\":\"down\",\"retries\":1}" == Right { name: "a", desired: Down, retries: 1 })
    <> expect "a document names the words" (Document.row group == "| `/group` | `name` string; `desired` `up`, `down` or `parked`; `retries` whole number, 0 to 9 | A group and what is wanted of it. |")
    <> expect "words are an OSC string"
      (O.tags group == "ssi" && O.decode group (O.encodeUnchecked group { name: "a", desired: Parked, retries: 2 }) == O.Accept { name: "a", desired: Parked, retries: 2 })
    <> expect "an unknown word in OSC is refused as such"
      (O.decode group (O.oscString "/group" <> O.oscString ",ssi" <> O.oscString "a" <> O.oscString "nope" <> [ 0, 0, 0, 1 ]) == O.Refuse "unknown-word")
    <> expect "words in a schema" (Json.stringify (Schema.schemaOf desired) == "{\"type\":\"string\",\"enum\":[\"up\",\"down\",\"parked\"]}")
    -- Defaults
    <> expect "an absent field with a default reads as the default" (J.decode "t" [ J.kind defaults identity ] "{\"t\":\"defaults\",\"name\":\"a\"}" == Right { name: "a", retries: 3 })
    <> expect "a field with a default, given" (J.decode "t" [ J.kind defaults identity ] "{\"t\":\"defaults\",\"name\":\"a\",\"retries\":5}" == Right { name: "a", retries: 5 })
    <> expect "a field with a default is always written" (Json.stringify (J.encode "t" defaults { name: "a", retries: 3 }) == "{\"t\":\"defaults\",\"name\":\"a\",\"retries\":3}")
    <> expect "a field with a default is not required" (Array.length (J.mechanical "t" defaults { name: "a", retries: 3 }) == 1 + 1 + 2 + 1)
    <> expect "a document gives the default" (Document.fieldsCell defaults == "`name` string; `retries` whole number, optional, default 3")
    <> expect "a field with a default has no place in OSC" (not (O.describes defaults))
    <> expect "a field doc has the default" (map _.default (fieldsOf (messageShape defaults)) == [ Nothing, Just "3" ])
    -- The new interpreter: JSON Schema 2020-12
    <> expect "a frame's JSON Schema"
      ( Json.stringify (Schema.frame "t" group) ==
          "{\"$schema\":\"https://json-schema.org/draft/2020-12/schema\",\"title\":\"/group\",\"description\":\"A group and what is wanted of it.\","
            <> "\"type\":\"object\",\"properties\":{\"t\":{\"const\":\"/group\"},\"name\":{\"type\":\"string\"},"
            <> "\"desired\":{\"type\":\"string\",\"enum\":[\"up\",\"down\",\"parked\"]},\"retries\":{\"type\":\"integer\",\"minimum\":0,\"maximum\":9}},"
            <> "\"required\":[\"t\",\"name\",\"desired\",\"retries\"],\"additionalProperties\":false}"
      )
    <> expect "2020-12 says null its own way, and a default"
      ( Json.stringify (Schema.document "d" (recordOf "d" ({ n: _, r: _ } <$> field "n" _.n (nullableWhole) "n" <*> optionalOr "r" _.r whole 3 "r")))
          == "{\"$schema\":\"https://json-schema.org/draft/2020-12/schema\",\"title\":\"d\",\"type\":\"object\",\"properties\":{\"n\":{\"anyOf\":[{\"type\":\"integer\"},{\"type\":\"null\"}]},\"r\":{\"type\":\"integer\",\"default\":3}},\"required\":[\"n\"],\"additionalProperties\":false}"
      )
    -- The documented interpreter
    <> expect "an interpreter written outside the core counts fields" (count nested == 2 && count (recordOf "e" (messageShape everything)) == 10 + 2)
    -- Evolution
    <> expect "the same description reads itself" (Array.null (unreadable { writer: group, reader: group }))
    <> expect "a field added, a closed reader refuses it"
      (map _.change (unreadable { writer: groupV2, reader: group }) == [ UnknownField ])
    <> expect "a field removed, the reader required it"
      (map _.change (unreadable { writer: group, reader: groupV2 }) == [ NotAlwaysWritten ])
    <> expect "a word added, an old reader does not know it"
      (map printIncompatibility (unreadable { writer: groupV3, reader: group }) == [ "desired: the reader does not know `sideways`" ])
    <> expect "a word removed, the new reader still reads what the old writer wrote, except that word"
      (map _.change (unreadable { writer: group, reader: groupV3 }) == [ UnknownWords [ "parked" ] ])
    <> expect "an open record takes a field it was not told of"
      (Array.null (unreadableValue { writer: openV2, reader: openV1 }))
    <> expect "a new rule on the reader's side, and a renamed message"
      (map printIncompatibility (unreadable { writer: groupLoose, reader: group }) == [ "the writer calls it `/group/loose`, the reader `/group`", "retries: the reader holds a rule the writer does not promise: too-many" ])
    <> expect "a value that may now be null"
      (map _.change (unreadableValue { writer: nullableWhole, reader: whole }) == [ MayBeNull ])
    <> expect "a number is read where a whole number was written, not the reverse"
      (Array.null (unreadableValue { writer: whole, reader: numberValue }) && map _.change (unreadableValue { writer: numberValue, reader: whole }) == [ Retyped { writer: "number", reader: "whole number" } ])
    -- The law: written, then read, gives back what was written; and what
    -- `check` passes, reading accepts.
    <> Array.concatMap roundTrip samples
    <> Array.concatMap (\value -> expect ("words: " <> toText desired value) (readJson desired (writeJson desired value) == Right value)) [ Up, Down, Parked ]
    <> expect "frames round-trip" (J.decode "t" [ J.kind everything identity ] (Json.stringify (J.encode "t" everything example)) == Right example)
    <> expect "OSC round-trips" (O.decode note (O.encodeUnchecked note noteExample) == O.Accept noteExample)
  where
  expect label holds = if holds then [] else [ label ]
  notePacket = O.encodeUnchecked note noteExample
  roundTrip (Sample use) = use \name value examples ->
    Array.concatMap
      ( \value' ->
          expect ("round trip: " <> name <> " " <> toText value value') (readJson value (writeJson value value') == Right value')
            <> expect ("check agrees with reading: " <> name) (isLeft (readJson value (writeJson value value')) == (check value value' /= Nothing))
      )
      examples

groupV2 :: Message { name :: String, desired :: Desired, retries :: Int, colour :: String }
groupV2 = message "/group" "With a colour." $
  { name: _, desired: _, retries: _, colour: _ }
    <$> field "name" _.name string "the group"
    <*> field "desired" _.desired desired "up, down or parked"
    <*> field "retries" _.retries (within "too-many" 0 9 whole) "how many tries"
    <*> field "colour" _.colour string "a colour"

data Desired3 = Up3 | Down3 | Sideways3

derive instance Eq Desired3

groupV3 :: Message { name :: String, desired :: Desired3, retries :: Int }
groupV3 = message "/group" "Sideways, not parked." $
  { name: _, desired: _, retries: _ }
    <$> field "name" _.name string "the group"
    <*> field "desired" _.desired
      ( oneOf
          ( case _ of
              Up3 -> "up"
              Down3 -> "down"
              Sideways3 -> "sideways"
          )
          [ Up3, Down3, Sideways3 ]
      )
      "up, down or sideways"
    <*> field "retries" _.retries (within "too-many" 0 9 whole) "how many tries"

groupLoose :: Message Group
groupLoose = message "/group/loose" "Any number of retries." $
  { name: _, desired: _, retries: _ }
    <$> field "name" _.name string "the group"
    <*> field "desired" _.desired desired "up, down or parked"
    <*> field "retries" _.retries whole "how many tries"

nullableWhole :: Value (Maybe Int)
nullableWhole = nullable whole

numberValue :: Value Number
numberValue = number

openV1 :: Value { id :: String }
openV1 = openRecordOf "v1" ({ id: _ } <$> field "id" _.id string "id")

openV2 :: Value { id :: String, later :: Maybe String }
openV2 = openRecordOf "v2" ({ id: _, later: _ } <$> field "id" _.id string "id" <*> optional "later" _.later string "later")
