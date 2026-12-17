-- | What Hawser puts on the wire, and what it says about it, for a corpus of
-- | descriptions: one line per fact. `Test.Golden.Expected` holds the lines
-- | as they were before the description became data (2026-12-17); the test
-- | asks for them unchanged. A change to a wire shows up here as a line that
-- | differs.
module Test.Golden (lines, Sample(..), sample, samples, everything, example, note, noteExample, nested, Nested, Note, Everything, Port) where

import Prelude

import Data.Argonaut.Core (Json)
import Data.Argonaut.Core as Json
import Data.Array as Array
import Data.Either (either)
import Data.Maybe (Maybe(..), isJust)
import Data.String as String
import Data.Tuple (Tuple(..))
import Hawser.Document as Document
import Hawser.Http as H
import Hawser.Json as J
import Hawser.Message (Message, Shape, field, message, openRecordOf, optional, recordOf)
import Hawser.OpenApi as OpenApi
import Hawser.Osc as O
import Hawser.Value (Value, anyJson, arrayOf, boolean, byte, bytes, finite, float32, fromText, int64, named, notNegative, nullable, number, schemaOf, string, such, tableOf, toText, whole, within)

type Port = { id :: String, name :: String }

type Everything =
  { label :: String
  , delay :: Number
  , count :: Int
  , payload :: Array Int
  , ports :: Array Port
  , holders :: Array (Tuple String Int)
  , maybe :: Maybe Number
  , anything :: Json
  , flag :: Boolean
  , note :: Maybe String
  }

port :: Value Port
port = recordOf "{id, name}" $ { id: _, name: _ }
  <$> field "id" _.id string "its id"
  <*> field "name" _.name string "its name"

everything :: Message Everything
everything = message "everything" "One of each kind of field." everythingShape

everythingShape :: Shape Everything Everything
everythingShape =
  { label: _, delay: _, count: _, payload: _, ports: _, holders: _, maybe: _, anything: _, flag: _, note: _ }
    <$> field "label" _.label string "a string"
    <*> field "delay" _.delay (notNegative 0.0 "negative-delay" number) "never in the past"
    <*> field "count" _.count (within "count-out-of-range" 1 16 whole) "a whole number"
    <*> field "data" _.payload bytes "the bytes"
    <*> field "ports" _.ports (arrayOf port) "records in an array"
    <*> field "holders" _.holders (tableOf (within "not-small" 0 9 whole)) "a table"
    <*> field "maybe" _.maybe (nullable (finite number)) "a number or null"
    <*> field "anything" _.anything anyJson "any JSON"
    <*> field "flag" _.flag boolean "true or false"
    <*> optional "note" _.note (named "a note" string) "may be left out"

example :: Everything
example =
  { label: "a"
  , delay: 1.5
  , count: 3
  , payload: [ 176, 3, 64 ]
  , ports: [ { id: "loop", name: "loop" } ]
  , holders: [ Tuple "sink" 2 ]
  , maybe: Nothing
  , anything: Json.fromArray [ Json.fromNumber 1.0 ]
  , flag: true
  , note: Just "n"
  }

tick :: Message { beat :: Number }
tick = message "/test/tick" "A beat." $ { beat: _ } <$> field "beat" _.beat (finite number) "the beat"

type Note = { port :: String, pitch :: Int, level :: Number, at :: Number, velocity :: Int }

note :: Message Note
note = message "/test/note" "A note, with one of each OSC type that needs care." $
  { port: _, pitch: _, level: _, at: _, velocity: _ }
    <$> field "port" _.port string "a string, so the packet has no one length"
    <*> field "pitch" _.pitch (within "not-seven-bit" 0 127 whole) "an int32"
    <*> field "level" _.level (finite float32) "a binary32"
    <*> field "at" _.at (notNegative 0.0 "time-before-epoch" int64) "an int64"
    <*> field "velocity" _.velocity byte "a byte"

noteExample :: Note
noteExample = { port: "IAC Tidal", pitch: 60, level: 0.5, at: 1794326400000000.0, velocity: 100 }

type Nested = { outer :: Array (Tuple String (Array { inner :: Maybe Int })) }

nested :: Value Nested
nested = openRecordOf "nested" $ { outer: _ }
  <$> field "outer" _.outer (tableOf (arrayOf (recordOf "inner" ({ inner: _ } <$> optional "inner" _.inner (within "big" 0 9 whole) "small")))) "deep"

-- | Each value's sentence and schema.
corpusValues :: Array (Tuple String String)
corpusValues =
  [ Tuple "string" (said string)
  , Tuple "boolean" (said boolean)
  , Tuple "number" (said number)
  , Tuple "whole" (said whole)
  , Tuple "float32" (said float32)
  , Tuple "int64" (said int64)
  , Tuple "anyJson" (said anyJson)
  , Tuple "nullable" (said (nullable whole))
  , Tuple "nullable-record" (said (nullable port))
  , Tuple "array" (said (arrayOf string))
  , Tuple "table" (said (tableOf number))
  , Tuple "byte" (said byte)
  , Tuple "bytes" (said bytes)
  , Tuple "finite" (said (finite number))
  , Tuple "within" (said (within "x" 1 16 whole))
  , Tuple "notNegative" (said (notNegative 0.0 "y" number))
  , Tuple "such" (said (such "z" "short" (\text -> String.length text < 4) string))
  , Tuple "named" (said (named "a name" (within "x" 1 2 whole)))
  , Tuple "record" (said port)
  , Tuple "nested" (said nested)
  ]
  where
  said :: forall a. Value a -> String
  said value = Json.stringify (schemaOf value)

texts :: Array String
texts =
  [ "{\"outer\":{}}"
  , "{\"outer\":{\"a\":[{\"inner\":3},{}]}}"
  , "{\"outer\":{\"a\":[{\"inner\":10}]}}"
  , "{\"outer\":{\"a\":[{\"inner\":null}]},\"more\":1}"
  , "{\"outer\":{\"a\":[{\"inner\":1,\"x\":2}]}}"
  , "{\"outer\":{\"a\":{}}}"
  , "{\"outer\":[]}"
  , "{}"
  , "[]"
  , "nonsense"
  ]

packets :: Array (Tuple String (Array Int))
packets =
  [ Tuple "good" good
  , Tuple "pitch-high" (O.encodeUnchecked note noteExample { pitch = 200 })
  , Tuple "velocity-high" (O.encodeUnchecked note noteExample { velocity = 300 })
  , Tuple "two-broken" (O.encodeUnchecked note noteExample { pitch = 200, velocity = 300 })
  , Tuple "negative-time" (O.encodeUnchecked note noteExample { at = -1.0 })
  , Tuple "time-past-2^53" (Array.take (Array.length good - 12) good <> [ 64, 0, 0, 0, 0, 0, 0, 0 ] <> Array.drop (Array.length good - 4) good)
  , Tuple "broken-and-unreadable" (O.encodeUnchecked note noteExample { pitch = 200, port = "x" } # \bytes' -> Array.take (O.addressLength note + 8) bytes' <> [ 255, 254, 0, 0 ] <> Array.drop (O.addressLength note + 12) bytes')
  , Tuple "nan-level" (Array.take (Array.length good - 16) good <> [ 127, 192, 0, 0 ] <> Array.drop (Array.length good - 12) good)
  , Tuple "infinite-level" (Array.take (Array.length good - 16) good <> [ 127, 128, 0, 0 ] <> Array.drop (Array.length good - 12) good)
  ]
  where
  good = O.encodeUnchecked note noteExample

type Rename = { thing :: String, path :: String, by :: String, dry :: Maybe String, name :: String, note :: Maybe String }

rename :: H.Endpoint Rename { ok :: Boolean }
rename = H.endpoint "rename" "Rename a thing." H.Post
  ( (\thing path by dry renamed -> { thing, path, by, dry, name: renamed.name, note: renamed.note })
      <$> (H.literal "things" *> H.capture "thing" _.thing "the thing")
      <*> (H.literal "names" *> H.rest "path" _.path "where")
      <*> H.param "by" _.by "who"
      <*> H.optionalParam "dry" _.dry "whether to pretend"
      <*> H.body (\request -> { name: request.name, note: request.note })
        ( recordOf "a new name" $
            { name: _, note: _ }
              <$> field "name" _.name (such "empty-name" "not empty" (_ /= "") string) "the name"
              <*> optional "note" _.note string "a note"
        )
  )
  (H.json (recordOf "done" ({ ok: _ } <$> field "ok" _.ok boolean "true")))
  [ H.failure 404 "no such thing" (recordOf "a problem" ({ error: _ } <$> field "error" _.error string "why"))
  , H.failure 409 "too many" (recordOf "a count" ({ count: _ } <$> field "count" _.count (within "big" 0 9 whole) "how many"))
  ]

-- | A description and values of its type: the corpus of the round-trip
-- | law.
newtype Sample = Sample (forall z. (forall a. Eq a => String -> Value a -> Array a -> z) -> z)

sample :: forall a. Eq a => String -> Value a -> Array a -> Sample
sample name value examples = Sample \use -> use name value examples

samples :: Array Sample
samples =
  [ sample "string" string [ "", "a", "Café ♪", "\"quoted\"" ]
  , sample "boolean" boolean [ true, false ]
  , sample "number" number [ 0.0, -1.5, 1.0e300 ]
  , sample "whole" whole [ 0, -1, 2147483647 ]
  , sample "float32" float32 [ 0.5 ]
  , sample "int64" int64 [ 1794326400000000.0, -1.0 ]
  , sample "anyJson" anyJson [ Json.jsonNull, Json.fromArray [ Json.fromString "x" ] ]
  , sample "nullable" (nullable whole) [ Nothing, Just 3 ]
  , sample "nullable-record" (nullable port) [ Nothing, Just { id: "a", name: "b" } ]
  , sample "array" (arrayOf string) [ [], [ "a", "b" ] ]
  , sample "table" (tableOf number) [ [], [ Tuple "a" 1.0, Tuple "b" 2.0 ] ]
  , sample "byte" byte [ 0, 255 ]
  , sample "bytes" bytes [ [ 1 ], [ 0, 255 ] ]
  , sample "within" (within "x" 1 16 whole) [ 1, 16 ]
  , sample "notNegative" (notNegative 0.0 "y" number) [ 0.0, 3.5 ]
  , sample "record" port [ { id: "", name: "n" } ]
  , sample "nested" nested [ { outer: [] }, { outer: [ Tuple "a" [ { inner: Just 3 }, { inner: Nothing } ] ] } ]
  , sample "everything" (recordOf "everything" everythingShape) [ example, example { note = Nothing, maybe = Just 2.5 } ]
  ]

lines :: Array String
lines =
  [ "json " <> Json.stringify (J.encode "t" everything example)
  , "json-without-note " <> Json.stringify (J.encode "t" everything example { note = Nothing, maybe = Just 2.5 })
  , "row " <> Document.row everything
  , "row " <> Document.row tick
  , "row " <> Document.row note
  , "fields " <> Document.fieldsCell everything
  ]
    <> map (\testCase -> "json-case " <> testCase.name <> " " <> show testCase.accept <> " " <> testCase.why <> " " <> testCase.text) (J.mechanical "t" everything example)
    <> map (\(Tuple name said) -> "schema " <> name <> " " <> said) corpusValues
    <> map (\text -> "text " <> text <> " " <> show (isJust (fromText nested text))) texts
    <> map (\text -> "round " <> text <> " " <> show (map (toText nested) (fromText nested text))) texts
    <> map (\testCase -> "json-verdict " <> testCase.name <> " " <> show (either (const false) (const true) (J.decode "t" kinds testCase.text))) (J.mechanical "t" everything example)
    <>
      [ "osc-tick " <> show (O.encodeUnchecked tick { beat: 128.5 })
      , "osc-note " <> show (O.encodeUnchecked note noteExample)
      , "osc-tags " <> O.tags note <> " " <> O.tags tick
      , "osc-lengths " <> show (O.packetLength note) <> " " <> show (O.packetLength tick) <> " " <> show (O.addressLength note)
      , "osc-describes " <> show (O.describes everything) <> " " <> show (O.describes note)
      , "osc-encode " <> show (O.encode note noteExample { pitch = 200, velocity = 300 }) <> " " <> show (O.encode note noteExample { at = -1.0 })
      , "osc-values " <> Json.stringify (Json.fromArray (O.values note noteExample))
      ]
    <> map (\(Tuple name packet) -> "osc-packet " <> name <> " " <> arrival (O.decode note packet)) packets
    <> map (\testCase -> "osc-case " <> testCase.name <> " " <> testCase.expect <> " " <> testCase.why <> " " <> show testCase.bytes <> " " <> arrival (O.decode note testCase.bytes)) (O.mechanical note noteExample)
    <> map (\testCase -> "osc-case-tick " <> testCase.name <> " " <> testCase.expect <> " " <> show testCase.bytes <> " " <> arrival (O.decode tick testCase.bytes)) (O.mechanical tick { beat: 128.5 })
    <>
      [ "http-call " <> show (map H.target (H.call rename renameExample))
      , "http-body " <> show (map _.body (H.call rename renameExample))
      , "http-outcome " <> outcome (H.outcome rename 409 "{\"count\":10}") <> " " <> outcome (H.outcome rename 409 "{\"count\":1}") <> " " <> outcome (H.outcome rename 404 "{\"error\":\"e\"}")
      , "http-row " <> H.row (H.operation rename)
      , "openapi " <> Json.stringify (OpenApi.document { title: "t", version: "1", description: "d", server: "http://x", license: "MIT" } [ H.operation rename ])
      ]
  where
  kinds = [ J.kind everything identity ]
  renameExample = { thing: "a b", path: "x/y", by: "né", dry: Nothing, name: "new", note: Just "why" }
  arrival :: forall a. O.Arrival a -> String
  arrival = case _ of
    O.Accept _ -> "accept"
    O.Refuse tag -> "refuse " <> tag
    O.Other -> "other"
  outcome :: forall a. H.Outcome a -> String
  outcome = case _ of
    H.Replied _ -> "replied"
    H.Failed status _ -> "failed " <> show status
    H.Undeclared status _ -> "undeclared " <> show status
