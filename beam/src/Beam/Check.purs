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
import Hawser.Value (bytes, finite, number, string, tableOf, whole)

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
    <> expect "a NaN on the wire is refused, not crashed on"
      (O.decode tick (O.header tick <> [ 127, 248, 0, 0, 0, 0, 0, 0 ]) == O.Refuse "non-finite-value")
    <> expect "an infinity on the wire is refused"
      (O.decode tick (O.header tick <> [ 127, 240, 0, 0, 0, 0, 0, 0 ]) == O.Refuse "non-finite-value")
  where
  written = Json.stringify (J.encode "t" sent example)
  packet = O.encodeUnchecked tick { beat: 128.5 }
  expect label holds = if holds then [] else [ label ]
