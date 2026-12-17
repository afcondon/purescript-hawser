-- | Hawser against a small protocol of its own: one JSON message with every
-- | kind of field, one OSC message, and the mechanical cases of each.
module Test.Main (main) where

import Prelude

import Data.Argonaut.Core as Json
import Data.Array as Array
import Data.Either (Either(..), isRight)
import Data.Foldable (for_)
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)
import Effect.Exception (throw)
import Foreign.Object as Object
import Hawser.Document as Document
import Hawser.Http as H
import Hawser.Json as J
import Hawser.Message (Message, field, message, openRecordOf, optional, recordOf)
import Hawser.OpenApi as OpenApi
import Hawser.Osc as O
import Test.Described as Described
import Test.Golden as Golden
import Test.Golden.Expected as Expected
import Hawser.Value (Value, fromText, toText, arrayOf, boolean, bytes, finite, float32, int64, notNegative, number, string, such, tableOf, whole)

type Port = { id :: String, name :: String }

type Everything =
  { label :: String
  , delay :: Number
  , count :: Int
  , payload :: Array Int
  , ports :: Array Port
  , holders :: Array (Tuple String Int)
  }

everything :: Message Everything
everything = message "everything" "One of each kind of field." $
  { label: _, delay: _, count: _, payload: _, ports: _, holders: _ }
    <$> field "label" _.label string "a string"
    <*> field "delay" _.delay (notNegative 0.0 "negative-delay" number) "never in the past"
    <*> field "count" _.count whole "a whole number"
    <*> field "data" _.payload bytes "the bytes"
    <*> field "ports" _.ports (arrayOf port) "records in an array"
    <*> field "holders" _.holders (tableOf whole) "a table"
  where
  port = recordOf "{id, name}" $ { id: _, name: _ }
    <$> field "id" _.id string "its id"
    <*> field "name" _.name string "its name"

data Frame = Everything Everything | Tick { beat :: Number }

derive instance Eq Frame

tick :: Message { beat :: Number }
tick = message "/test/tick" "A beat." $ { beat: _ } <$> field "beat" _.beat (finite number) "the beat"

jsonTick :: Message { beat :: Number }
jsonTick = message "tick" "A beat." $ { beat: _ } <$> field "beat" _.beat (finite number) "the beat"

type Note = { port :: String, pitch :: Int, level :: Number, at :: Number }

note :: Message Note
note = message "/test/note" "A note, with one of each OSC type that needs care." $
  { port: _, pitch: _, level: _, at: _ }
    <$> field "port" _.port string "a string, so the packet has no one length"
    <*> field "pitch" _.pitch whole "an int32"
    <*> field "level" _.level float32 "a binary32"
    <*> field "at" _.at int64 "an int64"

-- | 0.5 is exact in binary32; the time is the anchor's canonical one.
noteExample :: Note
noteExample = { port: "IAC Tidal", pitch: 60, level: 0.5, at: 1794326400000000.0 }

notePacket :: Array Int
notePacket = O.encodeUnchecked note noteExample

kinds :: Array (J.Kind Frame)
kinds = [ J.kind everything Everything, J.kind jsonTick Tick ]

example :: Everything
example =
  { label: "a"
  , delay: 1.5
  , count: 3
  , payload: [ 176, 3, 64 ]
  , ports: [ { id: "loop", name: "loop" } ]
  , holders: [ Tuple "sink" 2 ]
  }

type Rename = { thing :: String, path :: String, by :: String, dry :: Maybe String, name :: String, note :: Maybe String }

-- | An operation with one of everything: a literal, a capture, the rest of
-- | the path, a required and an optional parameter, and a body with a rule
-- | and an optional field.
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
  [ H.failure 404 "no such thing" (recordOf "a problem" ({ error: _ } <$> field "error" _.error string "why")) ]

renameExample :: Rename
renameExample = { thing: "a b", path: "x/y", by: "né", dry: Nothing, name: "new", note: Nothing }

main :: Effect Unit
main = do
  let
    written = Json.stringify (J.encode "t" everything example)
    jsonCases = J.mechanical "t" everything example
    oscCases = O.mechanical tick { beat: 128.5 }
    packet = O.encodeUnchecked tick { beat: 128.5 }
    failures =
      -- The frame is the tag, then the fields in the order described.
      expect "encode"
        (written == """{"t":"everything","label":"a","delay":1.5,"count":3,"data":[176,3,64],"ports":[{"id":"loop","name":"loop"}],"holders":{"sink":2}}""")
        <> expect "round trip" (J.decode "t" kinds written == Right (Everything example))
        <> expect "unknown kind" (J.decode "t" kinds """{"t":"nothing"}""" == Left (J.UnknownKind "nothing"))
        <> expect "no tag" (J.decode "t" kinds """{"label":"a"}""" == Left J.NoTag)
        <> expect "a broken rule is refused"
          (not (isRight (J.decode "t" kinds """{"t":"everything","label":"a","delay":-1,"count":3,"data":[1],"ports":[],"holders":{}}""")))
        <> expect "an empty payload is refused"
          (not (isRight (J.decode "t" kinds """{"t":"everything","label":"a","delay":0,"count":3,"data":[],"ports":[],"holders":{}}""")))
        <> expect "a byte past 255 is refused"
          (not (isRight (J.decode "t" kinds """{"t":"everything","label":"a","delay":0,"count":3,"data":[256],"ports":[],"holders":{}}""")))
        <> expect "a record with a key too many is refused"
          (not (isRight (J.decode "t" kinds """{"t":"everything","label":"a","delay":0,"count":3,"data":[1],"ports":[{"id":"a","name":"a","x":1}],"holders":{}}""")))
        -- One accepted, then per field a missing and a wrong type, then one extra.
        <> expect "mechanical JSON count" (Array.length jsonCases == 1 + 6 + 6 + 1)
        <> Array.concatMap
          (\testCase -> expect ("json/" <> testCase.name) (isRight (J.decode "t" kinds testCase.text) == testCase.accept))
          jsonCases
        -- "/test/tick" is 10 characters, so 12 bytes; ",d" is 4; a double is 8.
        <> expect "osc header" (O.addressLength tick == 12 && O.packetLength tick == Just 24)
        <> expect "osc packet"
          (packet == O.oscString "/test/tick" <> O.oscString ",d" <> [ 64, 96, 16, 0, 0, 0, 0, 0 ])
        <> expect "osc round trip" (O.decode tick packet == O.Accept { beat: 128.5 })
        <> expect "osc encode refuses a broken rule" (O.encode tick { beat: 1.0 / 0.0 } == Left "non-finite-value")
        <> expect "osc refuses a NaN"
          (O.decode tick (O.encodeUnchecked tick { beat: 0.0 / 0.0 }) == O.Refuse "non-finite-value")
        <> expect "osc wrong tag"
          (O.decode tick (O.oscString "/test/tick" <> O.oscString ",f" <> [ 0, 0, 0, 0 ]) == O.Refuse "wrong-type-tags")
        <> expect "a JSON-only message has no OSC layout" (not (O.describes everything) && O.describes tick)
        -- "/test/note" is 10 characters, so 12 bytes; ",sifh" is 8; then a
        -- padded string, an int32, a binary32 and an int64.
        <> expect "a string has no one length" (O.packetLength note == Nothing)
        <> expect "osc string packet"
          ( notePacket == O.oscString "/test/note" <> O.oscString ",sifh" <> O.oscString "IAC Tidal"
              <> [ 0, 0, 0, 60 ]
              <> [ 63, 0, 0, 0 ]
              <> [ 0, 6, 95, 238, 43, 174, 224, 0 ]
          )
        <> expect "osc string round trip" (O.decode note notePacket == O.Accept noteExample)
        <> expect "a name of four characters is padded by four NULs"
          (O.decode note (O.encodeUnchecked note noteExample { port = "FH-2" }) == O.Accept noteExample { port = "FH-2" })
        <> expect "non-ASCII names survive"
          (O.decode note (O.encodeUnchecked note noteExample { port = "Café ♪" }) == O.Accept noteExample { port = "Café ♪" })
        <> expect "a string with no terminator is refused"
          (O.decode note (O.header note <> [ 73, 65, 67, 32 ]) == O.Refuse "wrong-length")
        <> expect "a string padded with something other than NULs is refused"
          ( O.decode note (O.header note <> [ 73, 0, 1, 0 ] <> Array.drop (Array.length (O.header note) + 12) notePacket)
              == O.Refuse "malformed-string"
          )
        <> expect "a time past 2^53 is refused"
          ( O.decode note (Array.take (Array.length notePacket - 8) notePacket <> [ 64, 0, 0, 0, 0, 0, 0, 0 ])
              == O.Refuse "out-of-range"
          )
        <> Array.concatMap
          (\testCase -> expect ("osc-note/" <> testCase.name) (O.verdictName (O.decode note testCase.bytes) == testCase.expect))
          (O.mechanical note noteExample)
        <> Array.concatMap
          (\testCase -> expect ("osc/" <> testCase.name) (O.verdictName (O.decode tick testCase.bytes) == testCase.expect))
          oscCases
        <> expect "document row"
          (Document.row jsonTick == "| `tick` | `beat` number, finite | A beat. |")
        -- HTTP
        <> expect "a call is the method, the path, the query and the body"
          ( H.call rename renameExample == Right
              { method: "POST", path: [ "things", "a b", "names", "x", "y" ], query: [ Tuple "by" "né" ], body: "{\"name\":\"new\"}" }
          )
        <> expect "a target is percent-encoded, and an optional parameter left out is not there"
          (map H.target (H.call rename renameExample) == Right "/things/a%20b/names/x/y?by=n%C3%A9")
        <> expect "what is sent arrives as what was meant"
          ((H.call rename renameExample <#> H.arrive rename) == Right (H.Accept renameExample))
        <> expect "an optional field left out arrives as nothing"
          ( H.arrive rename { method: "POST", path: [ "things", "a", "names", "x" ], query: [ Tuple "by" "me" ], body: "{\"name\":\"n\",\"note\":null}" }
              == H.Accept { thing: "a", path: "x", by: "me", dry: Nothing, name: "n", note: Nothing }
          )
        <> expect "another path is other" (H.arrive rename (renameWire { path = [ "things", "a", "titles", "x" ] }) == H.Other)
        <> expect "a path with nothing for the rest is refused" (isRefused (H.arrive rename (renameWire { path = [ "things", "a", "names" ] })))
        <> expect "this path under another method is the wrong method" (H.arrive rename (renameWire { method = "GET" }) == H.WrongMethod)
        <> expect "a required parameter left out is refused" (isRefused (H.arrive rename (renameWire { query = [] })))
        <> expect "a parameter given empty is left out" (isRefused (H.arrive rename (renameWire { query = [ Tuple "by" "" ] })))
        <> expect "a body that is not JSON is refused" (isRefused (H.arrive rename (renameWire { body = "name=n" })))
        <> expect "a body with an undeclared field is refused" (isRefused (H.arrive rename (renameWire { body = "{\"name\":\"n\",\"extra\":1}" })))
        <> expect "a body that breaks a rule is refused, and never sent"
          (isRefused (H.arrive rename (renameWire { body = "{\"name\":\"\"}" })) && H.call rename (renameExample { name = "" }) == Left "empty-name")
        <> expect "success is read" (H.outcome rename 200 "{\"ok\":true}" == H.Replied { ok: true })
        <> expect "success of another shape is undeclared" (H.outcome rename 200 "{\"ok\":1}" == H.Undeclared 200 "{\"ok\":1}")
        <> expect "a declared failure is that failure" (H.outcome rename 404 "{\"error\":\"no\"}" == H.Failed 404 "{\"error\":\"no\"}")
        <> expect "an undeclared status is undeclared" (H.outcome rename 500 "{\"error\":\"no\"}" == H.Undeclared 500 "{\"error\":\"no\"}")
        <> expect "the answer for success" (H.respond rename { ok: true } == { status: 200, contentType: "application/json", body: "{\"ok\":true}" })
        <> expect "an operation's template" ((H.operation rename).template == "/things/{thing}/names/{path}" && (H.operation rename).restParam == Just "path")
        <> expect "percent-decoding reverses encoding"
          (H.percentDecode (H.percentEncode "a/b c+né~") == Just "a/b c+né~" && H.percentEncode "a/b c+" == "a%2Fb%20c%2B")
        <> expect "a stray percent does not decode" (H.percentDecode "50%" == Nothing && H.percentDecode "%zz" == Nothing)
        <> expect "an open record ignores a field it was not told of"
          (fromText growing "{\"id\":\"a\",\"later\":true}" == Just { id: "a", note: Nothing })
        <> expect "an open record still needs its own fields" (fromText growing "{\"later\":true}" == Nothing)
        <> expect "an open record still checks a field's type" (fromText growing "{\"id\":3}" == Nothing)
        <> expect "an open record writes only what it describes" (toText growing { id: "a", note: Nothing } == "{\"id\":\"a\"}")
        <> expect "a closed record refuses the same field" (fromText closed "{\"id\":\"a\",\"later\":true}" == Nothing)
        <> expect "an OpenAPI document has the path and the method"
          ( ( Json.toObject (OpenApi.document { title: "t", version: "1", description: "d", server: "http://x", license: "MIT" } [ H.operation rename ])
                >>= Object.lookup "paths"
                >>= Json.toObject
                >>= Object.lookup "/things/{thing}/names/{path}"
                >>= Json.toObject
                <#> Object.keys
            ) == Just [ "post" ]
          )
  for_ failures \failure -> log ("FAIL  " <> failure)
  let golden = map ("golden: " <> _) goldenFailures <> Described.failures
  for_ golden \failure -> log ("FAIL  " <> failure)
  log
    ( show (Array.length jsonCases) <> " mechanical JSON cases, " <> show (Array.length oscCases)
        <> " mechanical OSC cases; "
        <> show (Array.length failures)
        <> " failures"
    )
  unless (Array.null failures && Array.null golden) (throw "Hawser disagrees with its own cases")
  where
  goldenFailures =
    (if Array.length Golden.lines == Array.length Expected.lines then [] else [ "the corpus has " <> show (Array.length Golden.lines) <> " lines, not " <> show (Array.length Expected.lines) ])
      <> Array.catMaybes (Array.zipWith (\got wanted -> if got == wanted then Nothing else Just ("was " <> wanted <> "\n          is  " <> got)) Golden.lines Expected.lines)
  expect label holds = if holds then [] else [ label ]
  growing :: Value { id :: String, note :: Maybe String }
  growing = openRecordOf "a record that may grow" $ { id: _, note: _ }
    <$> field "id" _.id string "its id"
    <*> optional "note" _.note string "a note"
  closed :: Value { id :: String, note :: Maybe String }
  closed = recordOf "a closed record" $ { id: _, note: _ }
    <$> field "id" _.id string "its id"
    <*> optional "note" _.note string "a note"
  renameWire = { method: "POST", path: [ "things", "a", "names", "x" ], query: [ Tuple "by" "me" ], body: "{\"name\":\"n\"}" }
  isRefused = case _ of
    H.Refuse _ -> true
    _ -> false
