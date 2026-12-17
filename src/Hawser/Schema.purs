-- | A value as a JSON Schema. An interpreter over `Hawser.Description`.
-- |
-- | Two dialects, because the two standards a reader may hold differ on
-- | `null`:
-- |
-- | - **OpenAPI 3.0** (`schemaOf`), for `Hawser.OpenApi`: a nullable value
-- |   is its schema with `"nullable": true`.
-- | - **JSON Schema 2020-12** (`document`, `frame`): a nullable value is
-- |   `anyOf` its schema and `{"type": "null"}`.
-- |
-- | A rule's limits reach the schema: `within` gives `minimum` and
-- | `maximum`, `notNegative` gives `minimum`, `bytes` gives `minItems`. A
-- | rule that is only a test (`such`) appears in the phrase and not here.
-- | Words give `enum`; a field with a default gives `default`.
-- |
-- | A schema says what a writer writes. A reader is more lenient in one
-- | place: it takes `null` for an optional field as if the field were left
-- | out, which a writer never does, so the schema does not allow it.
-- | (Checked against ajv 8's 2020-12 validator: every written example of
-- | the test corpus validates, and on frames and nested values the
-- | schema's verdict is the reader's, except for that `null`.)
module Hawser.Schema
  ( Dialect(..)
  , schemaOf
  , schemaIn
  , document
  , frame
  ) where

import Prelude

import Data.Argonaut.Core (Json)
import Data.Argonaut.Core as Json
import Data.Array as Array
import Data.Const (Const(..))
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..), fst)
import Foreign.Object as Object
import Hawser.Codec (writeJson)
import Hawser.Description (FieldInterpreter, Interpreter, Limit(..), Message, Openness(..), Shape, Value, interpret, messageMeaning, messageName, messageShape, runShape)

data Dialect = OpenApi30 | JsonSchema2020

derive instance Eq Dialect

-- | The schema of a value, as OpenAPI 3.0 says it.
schemaOf :: forall a. Value a -> Json
schemaOf = schemaIn OpenApi30

schemaIn :: forall a. Dialect -> Value a -> Json
schemaIn dialect = interpret (schemas dialect) >>> unwrap

-- | A JSON Schema 2020-12 document for a value, with a title.
document :: forall a. String -> Value a -> Json
document title value = case Json.toObject (schemaIn JsonSchema2020 value) of
  Just keywords -> Json.fromObject
    ( Object.fromFoldable
        ( [ Tuple "$schema" (Json.fromString "https://json-schema.org/draft/2020-12/schema")
          , Tuple "title" (Json.fromString title)
          ] <> Object.toUnfoldable keywords
        )
    )
  Nothing -> schemaIn JsonSchema2020 value

-- | A JSON Schema 2020-12 document for one message as a tagged JSON frame
-- | (`Hawser.Json.encode`): the tag, which must be the message's name, then
-- | its fields, and no other.
frame :: forall r. String -> Message r -> Json
frame tag described = object
  [ Tuple "$schema" (Json.fromString "https://json-schema.org/draft/2020-12/schema")
  , Tuple "title" (Json.fromString (messageName described))
  , Tuple "description" (Json.fromString (messageMeaning described))
  , Tuple "type" (Json.fromString "object")
  , Tuple "properties" $ object
      ( [ Tuple tag (object [ Tuple "const" (Json.fromString (messageName described)) ]) ]
          <> map (\property -> Tuple property.key property.schema) properties
      )
  , Tuple "required" (Json.fromArray (map Json.fromString ([ tag ] <> map _.key (Array.filter _.required properties))))
  , Tuple "additionalProperties" (Json.fromBoolean false)
  ]
  where
  properties = propertiesOf JsonSchema2020 (messageShape described)

object :: Array (Tuple String Json) -> Json
object = Object.fromFoldable >>> Json.fromObject

typed :: forall a. String -> Const Json a
typed name = Const (object [ Tuple "type" (Json.fromString name) ])

schemas :: Dialect -> Interpreter (Const Json)
schemas dialect =
  { string: typed "string"
  , boolean: typed "boolean"
  , number: typed "number"
  , float32: typed "number"
  , int64: typed "integer"
  , whole: typed "integer"
  , anyJson: Const (Json.fromObject Object.empty)
  , oneOf: \described -> Const (object [ Tuple "type" (Json.fromString "string"), Tuple "enum" (Json.fromArray (map (fst >>> Json.fromString) described.words)) ])
  , nullable: \(Const inner) -> Const case dialect of
      OpenApi30 -> case Json.toObject inner of
        Just fields -> Json.fromObject (Object.insert "nullable" (Json.fromBoolean true) fields)
        Nothing -> inner
      JsonSchema2020 -> object [ Tuple "anyOf" (Json.fromArray [ inner, object [ Tuple "type" (Json.fromString "null") ] ]) ]
  , arrayOf: \(Const item) -> Const (object [ Tuple "type" (Json.fromString "array"), Tuple "items" item ])
  , tableOf: \(Const item) -> Const (object [ Tuple "type" (Json.fromString "object"), Tuple "additionalProperties" item ])
  , named: \_ inner -> inner
  , rule: \described (Const inner) -> Const (Array.foldl limit inner described.limits)
  , record: \described ->
      let
        properties = propertiesOf dialect described.shape
      in
        Const $ object
          [ Tuple "type" (Json.fromString "object")
          , Tuple "properties" (object (properties <#> \property -> Tuple property.key property.schema))
          , Tuple "required" (Json.fromArray (map (_.key >>> Json.fromString) (Array.filter _.required properties)))
          , Tuple "additionalProperties" (Json.fromBoolean (described.openness == Open))
          ]
  }
  where
  -- A bound that is not a number says nothing a schema can check.
  limit schema = case _ of
    Minimum bound | Json.isNumber bound -> insert "minimum" bound schema
    Maximum bound | Json.isNumber bound -> insert "maximum" bound schema
    MinItems count -> insert "minItems" (Json.fromNumber (Int.toNumber count)) schema
    _ -> schema
  insert key keyword schema = fromMaybe schema (Json.toObject schema <#> Object.insert key keyword >>> Json.fromObject)

type Property = { key :: String, schema :: Json, required :: Boolean }

propertiesOf :: forall r a. Dialect -> Shape r a -> Array Property
propertiesOf dialect shape = unwrap (runShape listing shape)
  where
  listing :: FieldInterpreter r (Const (Array Property))
  listing =
    { required: \described -> Const [ { key: described.key, schema: schemaIn dialect described.value, required: true } ]
    , optional: \described -> Const [ { key: described.key, schema: schemaIn dialect described.value, required: false } ]
    , defaulted: \described ->
        let
          schema = schemaIn dialect described.value
          withDefault = fromMaybe schema (Json.toObject schema <#> Object.insert "default" (writeJson described.value described.default) >>> Json.fromObject)
        in
          Const [ { key: described.key, schema: withDefault, required: false } ]
    }
