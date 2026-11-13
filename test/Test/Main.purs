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
import Hawser.Document as Document
import Hawser.Json as J
import Hawser.Message (Message, field, message, recordOf)
import Hawser.Osc as O
import Hawser.Value (arrayOf, bytes, finite, float32, int64, notNegative, number, string, tableOf, whole)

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
  for_ failures \failure -> log ("FAIL  " <> failure)
  log
    ( show (Array.length jsonCases) <> " mechanical JSON cases, " <> show (Array.length oscCases)
        <> " mechanical OSC cases; "
        <> show (Array.length failures)
        <> " failures"
    )
  unless (Array.null failures) (throw "Hawser disagrees with its own cases")
  where
  expect label holds = if holds then [] else [ label ]
