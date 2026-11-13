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
  , decodeAny
  , tags
  , values
  ) where

import Prelude

import Data.Argonaut.Core (Json)
import Data.Array as Array
import Data.Char (toCharCode)
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits (toCharArray)
import Data.Tuple (snd)
import Hawser.Document as Document
import Hawser.Message (Message(..), OscShape, Shape(..))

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
describes (Message { shape: Shape shape }) = case shape.osc of
  Just _ -> true
  Nothing -> false

layoutOf :: forall r. Message r -> OscShape r r
layoutOf (Message { shape: Shape shape }) = case shape.osc of
  Just layout -> layout
  Nothing -> { tags: "", width: Just 0, toBytes: const [], extent: \at _ -> Just at, read: \_ _ -> Left "no-osc-layout" }

address :: forall r. Message r -> Array Int
address (Message { name }) = oscString name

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
encode described@(Message { shape: Shape shape }) record = case shape.check record of
  Just broken -> Left broken.tag
  Nothing -> Right (encodeUnchecked described record)

-- | The packet for any record, valid or not. For building test vectors.
encodeUnchecked :: forall r. Message r -> r -> Array Int
encodeUnchecked described record = header described <> (layoutOf described).toBytes record

-- | Read one datagram.
decode :: forall r. Message r -> Array Int -> Arrival r
decode described@(Message { shape: Shape shape }) packet =
  let
    layout = layoutOf described
    start = Array.length (header described)
  in
    if Array.take (addressLength described) packet /= address described then Other
    else if Array.take start packet /= header described then Refuse "wrong-type-tags"
    else if layout.extent start packet /= Just (Array.length packet) then Refuse "wrong-length"
    else case layout.read start packet of
      Left tag -> Refuse tag
      Right { value } -> case shape.check value of
        Just broken -> Refuse broken.tag
        Nothing -> Accept value

-- | A packet, and the verdict a reader must give it.
type Case = { name :: String, bytes :: Array Int, expect :: String, why :: String }

-- | The cases that follow from the description alone, built from one good
-- | example. A reader is checked against them; they are not computed from
-- | any reader.
mechanical :: forall r. Message r -> r -> Array Case
mechanical described@(Message { name }) example =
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

-- | The type tags of a message, without the comma: `siiiih`.
tags :: forall r. Message r -> String
tags described = (layoutOf described).tags

-- | A record's values in the order of its fields, as JSON, for a vector
-- | file that a replayer in any language can read.
values :: forall r. Message r -> r -> Array Json
values (Message { shape: Shape shape }) record = map snd (shape.toJson record)

-- | One message of a hand-written sum type: its address, its row in a
-- | document, and how a packet at that address becomes a value of the sum.
type Kind sum =
  { name :: String
  , tags :: String
  , row :: String
  , read :: Array Int -> Arrival sum
  }

kind :: forall r sum. Message r -> (r -> sum) -> Kind sum
kind described@(Message { name }) construct =
  { name, tags: tags described, row: Document.row described, read: decode described >>> map construct }

-- | Read a packet as one of several kinds: the first that does not say
-- | `Other`.
decodeAny :: forall sum. Array (Kind sum) -> Array Int -> Arrival sum
decodeAny kinds packet = case Array.uncons kinds of
  Nothing -> Other
  Just { head, tail } -> case head.read packet of
    Other -> decodeAny tail packet
    arrival -> arrival
