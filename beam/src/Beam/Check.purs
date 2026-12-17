-- | Hawser's behaviour on the BEAM, as a list of what failed. Run by
-- | `beam/check.sh`. No NaN is made here: the BEAM cannot hold one, which
-- | is the point of the last two checks.
module Beam.Check (failures) where

import Prelude

import Data.Argonaut.Core as Json
import Data.Array as Array
import Data.Either (Either(..), isRight)
import Data.Tuple (Tuple(..))
import Hawser.Json as J
import Hawser.Message (Message, field, message)
import Hawser.Osc as O
import Hawser.Value (bytes, finite, float32, int64, number, string, tableOf, whole)
import Data.Maybe (Maybe(..))
import Test.Described as Described
import Test.Golden as Golden
import Test.Golden.Expected as Expected

type Sent = { port :: String, payload :: Array Int, by :: String, holders :: Array (Tuple String Int) }

sent :: Message Sent
sent = message "sent" "To a watcher." $
  { port: _, payload: _, by: _, holders: _ }
    <$> field "port" _.port string "the output"
    <*> field "data" _.payload bytes "the bytes"
    <*> field "by" _.by string "the sender"
    <*> field "holders" _.holders (tableOf whole) "a table"

tick :: Message { beat :: Number }
tick = message "/test/tick" "A beat." $ { beat: _ } <$> field "beat" _.beat (finite number) "the beat"

type Note = { port :: String, pitch :: Int, level :: Number, at :: Number }

note :: Message Note
note = message "/test/note" "One of each OSC type that needs care." $
  { port: _, pitch: _, level: _, at: _ }
    <$> field "port" _.port string "a string"
    <*> field "pitch" _.pitch whole "an int32"
    <*> field "level" _.level float32 "a binary32"
    <*> field "at" _.at int64 "an int64"

noteExample :: Note
noteExample = { port: "IAC Tidal", pitch: 60, level: 0.5, at: 1794326400000000.0 }

data Frame = Sent Sent

derive instance Eq Frame

kinds :: Array (J.Kind Frame)
kinds = [ J.kind sent Sent ]

example :: Sent
example = { port: "sink", payload: [ 176, 3, 64 ], by: "alpha", holders: [ Tuple "sink" 2, Tuple "a" 1 ] }

failures :: Array String
failures =
  expect "the frame is the tag, then the fields in order"
    (written == """{"t":"sent","port":"sink","data":[176,3,64],"by":"alpha","holders":{"sink":2,"a":1}}""")
    <> expect "round trip" (J.decode "t" kinds written == Right (Sent example))
    <> Array.concatMap
      (\testCase -> expect ("json/" <> testCase.name) (isRight (J.decode "t" kinds testCase.text) == testCase.accept))
      (J.mechanical "t" sent example)
    <> expect "osc packet" (packet == O.oscString "/test/tick" <> O.oscString ",d" <> [ 64, 96, 16, 0, 0, 0, 0, 0 ])
    <> expect "osc round trip" (O.decode tick packet == O.Accept { beat: 128.5 })
    <> Array.concatMap
      (\testCase -> expect ("osc/" <> testCase.name) (O.verdictName (O.decode tick testCase.bytes) == testCase.expect))
      (O.mechanical tick { beat: 128.5 })
    <> expect "osc string packet"
      ( notePacket == O.oscString "/test/note" <> O.oscString ",sifh" <> O.oscString "IAC Tidal"
          <> [ 0, 0, 0, 60 ]
          <> [ 63, 0, 0, 0 ]
          <> [ 0, 6, 95, 238, 43, 174, 224, 0 ]
      )
    <> expect "osc string round trip" (O.decode note notePacket == O.Accept noteExample)
    <> expect "non-ASCII names survive"
      (O.decode note (O.encodeUnchecked note noteExample { port = "Café ♪" }) == O.Accept noteExample { port = "Café ♪" })
    <> expect "bytes that are not UTF-8 are refused"
      ( O.decode note (O.header note <> [ 255, 254, 0, 0 ] <> Array.drop (Array.length (O.header note) + 12) notePacket)
          == O.Refuse "malformed-string"
      )
    <> expect "a time past 2^53 is refused"
      ( O.decode note (Array.take (Array.length notePacket - 8) notePacket <> [ 64, 0, 0, 0, 0, 0, 0, 0 ])
          == O.Refuse "out-of-range"
      )
    <> Array.concatMap
      (\testCase -> expect ("osc-note/" <> testCase.name) (O.verdictName (O.decode note testCase.bytes) == testCase.expect))
      (O.mechanical note noteExample)
    <> expect "a NaN on the wire is refused, not crashed on"
      (O.decode tick (O.header tick <> [ 127, 248, 0, 0, 0, 0, 0, 0 ]) == O.Refuse "non-finite-value")
    <> expect "an infinity on the wire is refused"
      (O.decode tick (O.header tick <> [ 127, 240, 0, 0, 0, 0, 0, 0 ]) == O.Refuse "non-finite-value")
    -- The same corpus the JavaScript test holds to the same lines.
    <> expect ("the golden corpus has " <> show (Array.length Golden.lines) <> " lines") (Array.length Golden.lines == Array.length Expected.lines)
    <> Described.failures
    <> Array.catMaybes (Array.zipWith (\got wanted -> if got == wanted then Nothing else Just ("golden: was " <> wanted <> "\n      is  " <> got)) Golden.lines Expected.lines)
  where
  written = Json.stringify (J.encode "t" sent example)
  packet = O.encodeUnchecked tick { beat: 128.5 }
  notePacket = O.encodeUnchecked note noteExample
  expect label holds = if holds then [] else [ label ]
