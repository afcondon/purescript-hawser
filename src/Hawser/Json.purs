-- | Messages as tagged JSON objects: one object per frame, with one key
-- | (the tag) saying which message it is.
module Hawser.Json
  ( Kind
  , Failure(..)
  , Case
  , encode
  , decodeFields
  , kind
  , kindName
  , kindRow
  , nameOf
  , decode
  , failureText
  , mechanical
  ) where

import Prelude

import Data.Argonaut.Core (Json)
import Data.Argonaut.Core as Json
import Data.Argonaut.Parser (jsonParser)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Foreign.Object (Object)
import Foreign.Object as Object
import Hawser.Document as Document
import Hawser.Message (Message(..), Shape(..))

-- | The frame for a message: the tag first, then the fields in the order
-- | they were described.
encode :: forall r. String -> Message r -> r -> Json
encode tag (Message { name, shape: Shape shape }) record =
  Json.fromObject (Object.fromFoldable (Array.cons (Tuple tag (Json.fromString name)) (shape.toJson record)))

-- | Strict: every described field, of its type and satisfying its rule,
-- | and no field that was not described.
decodeFields :: forall r. String -> Message r -> Object Json -> Either String r
decodeFields tag (Message { shape: Shape shape }) object =
  case Array.find (\key -> key /= tag && not (Array.elem key keys)) (Object.keys object) of
    Just extra -> Left ("an undeclared field, " <> extra)
    Nothing -> shape.fromJson object
  where
  keys = map _.key shape.fields

-- | One message of a hand-written sum type: its name, and how a frame of
-- | that name becomes a value of the sum.
type Kind sum =
  { name :: String
  -- | Its row in a document's table.
  , row :: String
  , read :: String -> Object Json -> Either String sum
  }

kind :: forall r sum. Message r -> (r -> sum) -> Kind sum
kind described@(Message { name }) construct =
  { name, row: Document.row described, read: \tag object -> construct <$> decodeFields tag described object }

kindName :: forall sum. Kind sum -> String
kindName = _.name

kindRow :: forall sum. Kind sum -> String
kindRow = _.row

-- | Which message an encoded frame is: the value of its tag.
nameOf :: String -> Json -> String
nameOf tag frame = case Json.toObject frame >>= Object.lookup tag >>= Json.toString of
  Just name -> name
  Nothing -> ""

-- | Why a frame was not read. `UnknownKind` is a frame that may be
-- | somebody else's; the rest are frames that are simply wrong.
data Failure
  = NotJson String
  | NotAnObject
  | NoTag
  | UnknownKind String
  | Malformed String String

derive instance Eq Failure

failureText :: Failure -> String
failureText = case _ of
  NotJson why -> "not JSON: " <> why
  NotAnObject -> "not an object"
  NoTag -> "no tag"
  UnknownKind name -> "an unknown kind, " <> name
  Malformed name why -> name <> ": " <> why

-- | Read a frame as one of several kinds.
decode :: forall sum. String -> Array (Kind sum) -> String -> Either Failure sum
decode tag kinds text =
  case jsonParser text of
    Left why -> Left (NotJson why)
    Right json -> case Json.toObject json of
      Nothing -> Left NotAnObject
      Just object -> case Object.lookup tag object >>= Json.toString of
        Nothing -> Left NoTag
        Just name -> case Array.find (\candidate -> candidate.name == name) kinds of
          Nothing -> Left (UnknownKind name)
          Just found -> case found.read tag object of
            Left why -> Left (Malformed name why)
            Right value -> Right value

-- | A frame as text, and whether a strict reader accepts it.
type Case = { name :: String, text :: String, accept :: Boolean, why :: String }

-- | The cases that follow from the description alone, built from one good
-- | example: the example itself; each field missing; each field holding
-- | the wrong type; and one field too many. A reader is checked against
-- | them; they are not computed from any reader.
mechanical :: forall r. String -> Message r -> r -> Array Case
mechanical tag described@(Message { name, shape: Shape shape }) example =
  [ { name, text: Json.stringify good, accept: true, why: "a well-formed " <> name } ]
    <> (Array.filter _.required shape.fields <#> \{ key } -> refused (name <> "-no-" <> key) (Object.delete key fields) (key <> " is required"))
    <> Array.concatMap wrongType shape.wrong
    <> [ refused (name <> "-extra-field") (Object.insert "undeclared" (Json.fromBoolean true) fields) "no undeclared fields" ]
  where
  good = encode tag described example
  fields = case Json.toObject good of
    Just object -> object
    Nothing -> Object.empty
  refused caseName object why = { name: caseName, text: Json.stringify (Json.fromObject object), accept: false, why }
  wrongType (Tuple key wrongs) = case Array.head wrongs of
    Nothing -> []
    Just wrong -> [ refused (name <> "-" <> key <> "-wrong-type") (Object.insert key wrong fields) (key <> " of another type") ]
