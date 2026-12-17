-- | A value as JSON: written, read strictly with the place of any refusal,
-- | and checked against its rules. Interpreters over `Hawser.Description`.
module Hawser.Codec
  ( writeJson
  , readJson
  , readText
  , fromText
  , toText
  , check
  , wrongOf
  , writeFields
  , readFields
  , checkFields
  , keysOf
  ) where

import Prelude

import Data.Argonaut.Core (Json)
import Data.Argonaut.Core as Json
import Data.Argonaut.Parser (jsonParser)
import Data.Array as Array
import Data.Const (Const(..))
import Data.Either (Either(..), hush, note)
import Data.Foldable (findMap)
import Data.FunctorWithIndex (mapWithIndex)
import Data.Int as Int
import Data.Maybe (Maybe(..), maybe)
import Data.Maybe.First (First(..))
import Data.Newtype (unwrap)
import Data.Traversable (sequence, traverse)
import Data.Tuple (Tuple(..), fst)
import Foreign.Object (Object)
import Foreign.Object as Object
import Hawser.Description (FieldInterpreter, Interpreter, Openness(..), Shape, Value, interpret, runShape)
import Hawser.Refusal (Reason(..), Refusal(..), Step(..), refusal, within)
import Hawser.Says (saying)

-- ── Writing ────────────────────────────────────────────────────────────────

newtype Writer a = Writer (a -> Json)

writeJson :: forall a. Value a -> a -> Json
writeJson value = case interpret writing value of
  Writer write -> write

toText :: forall a. Value a -> a -> String
toText value = writeJson value >>> Json.stringify

writing :: Interpreter Writer
writing =
  { string: Writer Json.fromString
  , boolean: Writer Json.fromBoolean
  , number: Writer Json.fromNumber
  , float32: Writer Json.fromNumber
  , int64: Writer Json.fromNumber
  , whole: Writer (Int.toNumber >>> Json.fromNumber)
  , anyJson: Writer identity
  , oneOf: \described -> Writer (described.word >>> Json.fromString)
  , nullable: \(Writer inner) -> Writer case _ of
      Just present -> inner present
      Nothing -> Json.jsonNull
  , arrayOf: \(Writer item) -> Writer (map item >>> Json.fromArray)
  , tableOf: \(Writer item) -> Writer (map (map item) >>> Object.fromFoldable >>> Json.fromObject)
  , named: \_ inner -> inner
  , rule: \_ inner -> inner
  , record: \described -> Writer (writeFields described.shape >>> Object.fromFoldable >>> Json.fromObject)
  }

-- | The fields of a record, each with its key, in the order described. An
-- | optional field with nothing in it is left out.
writeFields :: forall r a. Shape r a -> r -> Array (Tuple String Json)
writeFields shape = unwrap (runShape fieldWriting shape)

fieldWriting :: forall r. FieldInterpreter r (Const (r -> Array (Tuple String Json)))
fieldWriting =
  { required: \described -> Const \record -> [ Tuple described.key (writeJson described.value (described.get record)) ]
  , optional: \described -> Const \record -> case described.get record of
      Just present -> [ Tuple described.key (writeJson described.value present) ]
      Nothing -> []
  , defaulted: \described -> Const \record -> [ Tuple described.key (writeJson described.value (described.get record)) ]
  }

-- ── Reading ────────────────────────────────────────────────────────────────

-- | A reader, with what the value is called for an `Expected`.
data Reader a = Reader String (Json -> Either Refusal a)

-- | Strict: the value's type, every field it describes and no other (in a
-- | closed record), and every rule, inside and out. A refusal says where.
readJson :: forall a. Value a -> Json -> Either Refusal a
readJson value = case interpret reading value of
  Reader _ read -> read

-- | Read a value from JSON text.
readText :: forall a. Value a -> String -> Either Refusal a
readText value text = case jsonParser text of
  Left why -> Left (refusal (NotJson why))
  Right parsed -> readJson value parsed

-- | `readText`, without the reason.
fromText :: forall a. Value a -> String -> Maybe a
fromText value = readText value >>> hush

expected :: forall a. String -> Either Refusal a
expected says = Left (refusal (Expected says))

leaf :: forall a. String -> (Json -> Maybe a) -> Reader a
leaf says read = Reader says \json -> maybe (expected says) Right (read json)

reading :: Interpreter Reader
reading =
  { string: leaf (unwrap saying.string) Json.toString
  , boolean: leaf (unwrap saying.boolean) Json.toBoolean
  , number: leaf (unwrap saying.number) Json.toNumber
  , float32: leaf (unwrap saying.float32) Json.toNumber
  , int64: leaf (unwrap saying.int64) Json.toNumber
  , whole: leaf (unwrap saying.whole) (Json.toNumber >=> Int.fromNumber)
  , anyJson: leaf (unwrap saying.anyJson) Just
  , oneOf: \described ->
      let
        says = unwrap (saying.oneOf described)
      in
        leaf says \json -> Json.toString json >>= \word -> map (\(Tuple _ meant) -> meant) (Array.find (fst >>> eq word) described.words)
  , nullable: \(Reader says inner) -> Reader (unwrap (saying.nullable (Const says))) \json ->
      if Json.isNull json then Right Nothing
      else case inner json of
        Left (Refusal [] (Expected _)) -> expected (unwrap (saying.nullable (Const says)))
        read -> Just <$> read
  , arrayOf: \(Reader says item) ->
      let
        whole = unwrap (saying.arrayOf (Const says))
      in
        Reader whole \json -> case Json.toArray json of
          Nothing -> expected whole
          Just items -> sequence (mapWithIndex (\index -> item >>> lmapRefusal (within (Index index))) items)
  , tableOf: \(Reader says item) ->
      let
        whole = unwrap (saying.tableOf (Const says))
      in
        Reader whole \json -> case Json.toObject json of
          Nothing -> expected whole
          Just entries -> traverse
            (\(Tuple key json') -> Tuple key <$> lmapRefusal (within (Key key)) (item json'))
            (Object.toUnfoldable entries :: Array (Tuple String Json))
  , named: \name (Reader _ inner) -> Reader name \json -> case inner json of
      Left (Refusal [] (Expected _)) -> expected name
      read -> read
  , rule: \described (Reader says inner) -> Reader (unwrap (saying.rule described (Const says))) \json -> do
      read <- inner json
      if described.holds read then Right read
      else Left (refusal (Breaks { tag: described.tag, says: described.says }))
  , record: \described -> Reader described.says \json -> case Json.toObject json of
      Nothing -> expected described.says
      Just object -> case described.openness of
        Open -> readFields described.shape object
        Closed ->
          let
            keys = keysOf described.shape
          in
            case Array.find (\key -> not (Array.elem key keys)) (Object.keys object) of
              Just extra -> Left (Refusal [ Key extra ] Undeclared)
              Nothing -> readFields described.shape object
  }

lmapRefusal :: forall a. (Refusal -> Refusal) -> Either Refusal a -> Either Refusal a
lmapRefusal f = case _ of
  Left refused -> Left (f refused)
  Right read -> Right read

newtype FieldsReader a = FieldsReader (Object Json -> Either Refusal a)

instance Functor FieldsReader where
  map f (FieldsReader read) = FieldsReader (read >>> map f)

instance Apply FieldsReader where
  apply (FieldsReader first) (FieldsReader second) = FieldsReader \object -> first object <*> second object

instance Applicative FieldsReader where
  pure value = FieldsReader \_ -> Right value

-- | The fields described, from an object, in order; the first refused says
-- | where. Fields that were not described are not looked at: a closed
-- | record refuses them before this.
readFields :: forall r a. Shape r a -> Object Json -> Either Refusal a
readFields shape = case runShape fieldReading shape of
  FieldsReader read -> read

fieldReading :: forall r. FieldInterpreter r FieldsReader
fieldReading =
  { required: \described -> FieldsReader \object -> do
      json <- note (Refusal [ Key described.key ] Missing) (Object.lookup described.key object)
      lmapRefusal (within (Key described.key)) (readJson described.value json)
  , optional: \described -> FieldsReader \object -> case Object.lookup described.key object of
      Nothing -> Right Nothing
      Just json | Json.isNull json -> Right Nothing
      Just json -> Just <$> lmapRefusal (within (Key described.key)) (readJson described.value json)
  , defaulted: \described -> FieldsReader \object -> case Object.lookup described.key object of
      Nothing -> Right described.default
      Just json -> lmapRefusal (within (Key described.key)) (readJson described.value json)
  }

-- | The keys of the fields described, in order.
keysOf :: forall r a. Shape r a -> Array String
keysOf shape = unwrap (runShape keyListing shape)
  where
  keyListing :: FieldInterpreter r (Const (Array String))
  keyListing =
    { required: \described -> Const [ described.key ]
    , optional: \described -> Const [ described.key ]
    , defaulted: \described -> Const [ described.key ]
    }

-- ── Rules ──────────────────────────────────────────────────────────────────

newtype Checker a = Checker (a -> Maybe Refusal)

-- | The first rule a value breaks, if any, and where: inner rules before
-- | outer ones, fields and items in order.
check :: forall a. Value a -> a -> Maybe Refusal
check value = case interpret checking value of
  Checker broken -> broken

checking :: Interpreter Checker
checking =
  { string: none
  , boolean: none
  , number: none
  , float32: none
  , int64: none
  , whole: none
  , anyJson: none
  , oneOf: \_ -> none
  , nullable: \(Checker inner) -> Checker (_ >>= inner)
  , arrayOf: \(Checker item) -> Checker \items ->
      findMap identity (mapWithIndex (\index -> item >>> map (within (Index index))) items)
  , tableOf: \(Checker item) -> Checker (findMap \(Tuple key entry) -> within (Key key) <$> item entry)
  , named: \_ inner -> inner
  , rule: \described (Checker inner) -> Checker \candidate -> case inner candidate of
      Just broken -> Just broken
      Nothing ->
        if described.holds candidate then Nothing
        else Just (refusal (Breaks { tag: described.tag, says: described.says }))
  , record: \described -> Checker (checkFields described.shape)
  }
  where
  none :: forall a. Checker a
  none = Checker (const Nothing)

-- | The first rule broken by a record's fields, in field order.
checkFields :: forall r a. Shape r a -> r -> Maybe Refusal
checkFields shape = runShape fieldChecking shape # \(Const first) record -> unwrap (first record)

fieldChecking :: forall r. FieldInterpreter r (Const (r -> First Refusal))
fieldChecking =
  { required: \described -> Const \record -> First (within (Key described.key) <$> check described.value (described.get record))
  , optional: \described -> Const \record -> First (described.get record >>= check described.value >>> map (within (Key described.key)))
  , defaulted: \described -> Const \record -> First (within (Key described.key) <$> check described.value (described.get record))
  }

-- ── Values that are not of a type ──────────────────────────────────────────

-- | JSON that is not of a value's type, for cases a reader must refuse. The
-- | first is the one `Hawser.Json.mechanical` uses.
wrongOf :: forall a. Value a -> Array Json
wrongOf = interpret wronging >>> unwrap

wronging :: Interpreter (Const (Array Json))
wronging =
  { string: Const [ Json.fromNumber 3.0 ]
  , boolean: Const [ Json.fromString "true" ]
  , number: Const [ Json.fromString "3" ]
  , float32: Const [ Json.fromString "3" ]
  , int64: Const [ Json.fromString "1" ]
  , whole: Const [ Json.fromNumber 1.5, Json.fromString "1" ]
  , anyJson: Const []
  , oneOf: \described -> Const ([ Json.fromNumber 3.0 ] <> unknownWord (map fst described.words))
  , nullable: \(Const inner) -> Const inner
  , arrayOf: \(Const item) -> Const ([ Json.fromString "x" ] <> map (Array.singleton >>> Json.fromArray) (Array.take 1 item))
  , tableOf: \(Const item) -> Const ([ Json.fromString "x" ] <> map (\bad -> Json.fromObject (Object.singleton "k" bad)) (Array.take 1 item))
  , named: \_ inner -> inner
  , rule: \_ inner -> inner
  , record: \_ -> Const [ Json.fromString "x" ]
  }
  where
  -- A word that is none of them: the longest, with a letter more.
  unknownWord words = [ Json.fromString (Array.foldl (\longest word -> if word > longest then word else longest) "" words <> "-not") ]
