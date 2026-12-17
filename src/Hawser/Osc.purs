-- | Messages as OSC packets: one bare message per datagram, the message's
-- | name as the address, and the fields as its arguments in order.
-- |
-- | The rule for an arrival is the one `/link/anchor` set
-- | (binnacle/conformance/LINK-ANCHOR.md):
-- |
-- | 1. If the packet does not begin with the address, it is `Other`:
-- |    somebody else's message, not an error, not counted.
-- | 2. Otherwise, if the type tags are not exactly the described ones, or
-- |    the arguments do not end exactly where the packet does, it is
-- |    refused.
-- | 3. Otherwise the fields are read and their rules applied.
module Hawser.Osc
  ( Arrival(..)
  , Case
  , describes
  , header
  , addressLength
  , packetLength
  , encode
  , encodeUnchecked
  , decode
  , verdictName
  , refusalOf
  , oscString
  , mechanical
  , Kind
  , kind
  , kindName
  , kindTags
  , kindRow
  , decodeAny
  , tags
  , values
  , explain
  ) where

import Prelude

import Data.Argonaut.Core (Json)
import Data.Array as Array
import Data.Char (toCharCode)
import Data.Either (Either(..), note)
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits (toCharArray)
import Data.Tuple (fst, snd)
import Hawser.Bytes (float32FromBytes, float32ToBytes, float64FromBytes, float64ToBytes, int32FromBytes, int32ToBytes, int64FromBytes, int64ToBytes, utf8FromBytes, utf8ToBytes)
import Hawser.Codec (checkFields, writeFields)
import Hawser.Description (FieldInterpreter, Interpreter, Value, interpret, runShape)
import Hawser.Document as Document
import Hawser.Message (Message, messageName, messageShape)
import Hawser.Refusal (Reason(..), Refusal(..), Step(..), refusal, refusalTag)

data Arrival a
  = Accept a
  -- | Addressed to us and not usable. The tag says why. Count it.
  | Refuse String
  -- | Never this message.
  | Other

derive instance Eq a => Eq (Arrival a)
derive instance Functor Arrival

verdictName :: forall a. Arrival a -> String
verdictName = case _ of
  Accept _ -> "accept"
  Refuse _ -> "refuse"
  Other -> "other"

refusalOf :: forall a. Arrival a -> Maybe String
refusalOf = case _ of
  Refuse tag -> Just tag
  _ -> Nothing

-- | An OSC string: the characters, a NUL, then NULs to a multiple of four.
oscString :: String -> Array Int
oscString text =
  let
    characters = map toCharCode (toCharArray text) <> [ 0 ]
    padding = (4 - Array.length characters `mod` 4) `mod` 4
  in
    characters <> Array.replicate padding 0

-- | Whether every field has a fixed OSC layout. A message that does not
-- | cannot be sent this way, and the functions below treat it as having
-- | no fields; check this in a test.
describes :: forall r. Message r -> Boolean
describes described = case oscShapeOf described of
  Just _ -> true
  Nothing -> false

oscShapeOf :: forall r. Message r -> Maybe (OscShape r r)
oscShapeOf described = case runShape laying (messageShape described) of
  OscFields laid -> laid

layoutOf :: forall r. Message r -> OscShape r r
layoutOf described = case oscShapeOf described of
  Just layout -> layout
  Nothing -> { tags: "", width: Just 0, toBytes: const [], extent: \at _ -> Just at, read: \_ _ -> Left (refusal (Misframed "no-osc-layout")) }

address :: forall r. Message r -> Array Int
address described = oscString (messageName described)

addressLength :: forall r. Message r -> Int
addressLength = address >>> Array.length

-- | The address and the type tags, each padded.
header :: forall r. Message r -> Array Int
header described = address described <> oscString ("," <> (layoutOf described).tags)

-- | The length of every packet of this message, when its fields are all of
-- | fixed size. A message with a string in it has no one length.
packetLength :: forall r. Message r -> Maybe Int
packetLength described = (layoutOf described).width <#> (_ + Array.length (header described))

-- | The packet for a record that satisfies every rule. A producer sends
-- | nothing else. The `Left` is the tag of the rule broken.
encode :: forall r. Message r -> r -> Either String (Array Int)
encode described record = case checkFields (messageShape described) record of
  Just broken -> Left (refusalTag broken)
  Nothing -> Right (encodeUnchecked described record)

-- | The packet for any record, valid or not. For building test vectors.
encodeUnchecked :: forall r. Message r -> r -> Array Int
encodeUnchecked described record = header described <> (layoutOf described).toBytes record

-- | Read one datagram. A refusal's tag is `explain`'s `refusalTag`.
decode :: forall r. Message r -> Array Int -> Arrival r
decode described packet = case examine described packet of
  Taken value -> Accept value
  Refused refused -> Refuse (refusalTag refused)
  NotOurs -> Other

-- | Why `decode` refuses a packet, and which field it was about, if it does.
explain :: forall r. Message r -> Array Int -> Maybe Refusal
explain described packet = case examine described packet of
  Refused refused -> Just refused
  _ -> Nothing

data Examined r = Taken r | Refused Refusal | NotOurs

-- | The bytes of every field are read before any rule is applied, so a
-- | packet with an unreadable field is refused for that, whatever its other
-- | fields hold.
examine :: forall r. Message r -> Array Int -> Examined r
examine described packet =
  let
    layout = layoutOf described
    start = Array.length (header described)
  in
    if Array.take (addressLength described) packet /= address described then NotOurs
    else if Array.take start packet /= header described then Refused (refusal (Misframed "wrong-type-tags"))
    else if layout.extent start packet /= Just (Array.length packet) then Refused (refusal (Misframed "wrong-length"))
    else case layout.read start packet of
      Left refused -> Refused refused
      Right { value } -> case checkFields (messageShape described) value of
        Just broken -> Refused broken
        Nothing -> Taken value

-- | A packet, and the verdict a reader must give it.
type Case = { name :: String, bytes :: Array Int, expect :: String, why :: String }

-- | The cases that follow from the description alone, built from one good
-- | example. A reader is checked against them; they are not computed from
-- | any reader.
mechanical :: forall r. Message r -> r -> Array Case
mechanical described example =
  [ { name: "example", bytes: good, expect: "accept", why: "a well-formed " <> name }
  , refused "no-arguments" (address described <> oscString ",") "the tags say nothing follows"
  , refused "address-only" (address described) "our address and then nothing"
  , refused "one-byte-short" (Array.take (Array.length good - 1) good) "one byte short"
  , refused "one-byte-over" (good <> [ 0 ]) "one byte long"
  , refused "tags-doubled" (address described <> oscString ("," <> ownTags <> ownTags) <> arguments <> arguments) "every argument twice"
  , other "empty" [] "nothing at all"
  , other "no-terminator" (Array.take (Array.length (toCharArray name)) (address described)) "too short to hold the address"
  , other "longer-address" (oscString (name <> "x") <> Array.drop (addressLength described) good) "our address is a prefix of it"
  , other "a-bundle" (oscString "#bundle" <> Array.replicate 8 0) "bundles are never sent"
  ]
  where
  good = encodeUnchecked described example
  ownTags = (layoutOf described).tags
  arguments = Array.drop (Array.length (header described)) good
  refused caseName bytes why = { name: caseName, bytes, expect: "refuse", why }
  other caseName bytes why = { name: caseName, bytes, expect: "other", why }
  name = messageName described

-- | The type tags of a message, without the comma: `siiiih`.
tags :: forall r. Message r -> String
tags described = (layoutOf described).tags

-- | A record's values in the order of its fields, as JSON, for a vector
-- | file that a replayer in any language can read.
values :: forall r. Message r -> r -> Array Json
values described record = map snd (writeFields (messageShape described) record)

-- | One message of a hand-written sum type: its address, its row in a
-- | document, and how a packet at that address becomes a value of the sum.
newtype Kind sum = Kind
  { name :: String
  , tags :: String
  , row :: String
  , read :: Array Int -> Arrival sum
  }

kind :: forall r sum. Message r -> (r -> sum) -> Kind sum
kind described construct = Kind
  { name: messageName described, tags: tags described, row: Document.row described, read: decode described >>> map construct }

kindName :: forall sum. Kind sum -> String
kindName (Kind described) = described.name

-- | The type tags, without the comma.
kindTags :: forall sum. Kind sum -> String
kindTags (Kind described) = described.tags

-- | Its row in a document's table.
kindRow :: forall sum. Kind sum -> String
kindRow (Kind described) = described.row

-- | Read a packet as one of several kinds: the first that does not say
-- | `Other`.
decodeAny :: forall sum. Array (Kind sum) -> Array Int -> Arrival sum
decodeAny kinds packet = case Array.uncons kinds of
  Nothing -> Other
  Just { head: Kind head, tail } -> case head.read packet of
    Other -> decodeAny tail packet
    arrival -> arrival

-- ── Layout: the OSC interpreter ────────────────────────────────────────────

-- | A value's place in an OSC packet: the type tag character and the bytes.
-- |
-- | `extent` says where the value ends, given where it starts, or `Nothing`
-- | if the packet ends first. `fromBytes` reads the value's own bytes, and
-- | fails with a tag when they are not a value this runtime can hold.
-- | `width` is known for a value of fixed size.
type Layout a =
  { tag :: String
  , width :: Maybe Int
  , toBytes :: a -> Array Int
  , extent :: Int -> Array Int -> Maybe Int
  , fromBytes :: Array Int -> Either String a
  }

-- | `Nothing` for a value with no fixed OSC layout.
newtype Laid a = Laid (Maybe (Layout a))

layoutOfValue :: forall a. Value a -> Maybe (Layout a)
layoutOfValue value = case interpret layouts value of
  Laid laid -> laid

-- | A value that is always the same number of bytes.
fixed :: forall a. String -> Int -> (a -> Array Int) -> (Array Int -> Maybe a) -> String -> Laid a
fixed tag width toBytes fromBytes unreadable = Laid $ Just
  { tag
  , width: Just width
  , toBytes
  , extent: \at packet -> if at + width <= Array.length packet then Just (at + width) else Nothing
  , fromBytes: fromBytes >>> note unreadable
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
        if Array.all (_ == 0) (Array.drop (Array.length characters) padded) then note "malformed-string" (utf8FromBytes characters)
        else Left "malformed-string"
  }

layouts :: Interpreter Laid
layouts =
  { string: Laid (Just stringLayout)
  , boolean: Laid Nothing
  , number: fixed "d" 8 float64ToBytes float64FromBytes "non-finite-value"
  , float32: fixed "f" 4 float32ToBytes float32FromBytes "non-finite-value"
  , int64: fixed "h" 8 int64ToBytes int64FromBytes "out-of-range"
  , whole: fixed "i" 4 int32ToBytes int32FromBytes "wrong-length"
  , anyJson: Laid Nothing
  , oneOf: \described -> Laid $ Just stringLayout
      { toBytes = described.word >>> stringLayout.toBytes
      , fromBytes = \padded -> do
          word <- stringLayout.fromBytes padded
          note "unknown-word" (snd <$> Array.find (fst >>> eq word) described.words)
      }
  , nullable: \_ -> Laid Nothing
  , arrayOf: \_ -> Laid Nothing
  , tableOf: \_ -> Laid Nothing
  , named: \_ inner -> inner
  , rule: \_ inner -> inner
  , record: \_ -> Laid Nothing
  }

-- | Fields laid end to end in an OSC packet. `extent` says where they end,
-- | given where they start, or `Nothing` if the packet ends first. `read`
-- | reads them from that start. `width` is known when every field is of
-- | fixed size.
type OscShape r a =
  { tags :: String
  , width :: Maybe Int
  , toBytes :: r -> Array Int
  , extent :: Int -> Array Int -> Maybe Int
  , read :: Int -> Array Int -> Either Refusal { value :: a, next :: Int }
  }

-- | `Nothing` once any field has no fixed OSC layout.
newtype OscFields r a = OscFields (Maybe (OscShape r a))

instance Functor (OscFields r) where
  map f (OscFields laid) = OscFields $ laid <#> \osc -> osc
    { read = \at packet -> osc.read at packet <#> \got -> { value: f got.value, next: got.next } }

instance Apply (OscFields r) where
  apply (OscFields first) (OscFields second) = OscFields ado
    one <- first
    two <- second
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

instance Applicative (OscFields r) where
  pure value = OscFields $ Just { tags: "", width: Just 0, toBytes: const [], extent: \at _ -> Just at, read: \at _ -> Right { value, next: at } }

-- | A field that may be left out has no place in a packet of fixed layout.
laying :: forall r. FieldInterpreter r (OscFields r)
laying =
  { required: \described -> OscFields $ layoutOfValue described.value <#> \layout ->
      { tags: layout.tag
      , width: layout.width
      , toBytes: described.get >>> layout.toBytes
      , extent: layout.extent
      , read: \at packet -> do
          next <- note (Refusal [ Key described.key ] (Misframed "wrong-length")) (layout.extent at packet)
          case layout.fromBytes (Array.slice at next packet) of
            Left tag -> Left (Refusal [ Key described.key ] (Unreadable tag))
            Right value -> Right { value, next }
      }
  , optional: \_ -> OscFields Nothing
  , defaulted: \_ -> OscFields Nothing
  }
