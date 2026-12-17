-- | A message: a name and a list of typed fields.
-- |
-- | The fields of a record `r` are described with an applicative, one
-- | `field` per key:
-- |
-- | ```purescript
-- | wanted :: Message { port :: String, by :: String }
-- | wanted = message "wanted" "To a holder: `by` wants the name." $
-- |   { port: _, by: _ }
-- |     <$> field "port" _.port name "the name wanted"
-- |     <*> field "by" _.by string "who wants it"
-- | ```
-- |
-- | That one value is walked by each transport (`Hawser.Json`,
-- | `Hawser.Osc`) and by `Hawser.Document`. A sum type over several
-- | messages is written by hand, so its constructors stay ordinary
-- | PureScript that the compiler checks.
module Hawser.Message
  ( module Described
  , optionalOr
  , recordOf
  , openRecordOf
  , FieldDoc
  , fieldsOf
  ) where

import Prelude

import Data.Argonaut.Core (Json)
import Data.Const (Const(..))
import Data.Maybe (Maybe(..))
import Data.Newtype (unwrap)
import Hawser.Codec (toText)
import Hawser.Description (Message, Shape, field, message, messageMeaning, messageName, messageShape, optional) as Described
import Hawser.Description (FieldInterpreter, Openness(..), Shape, Value, defaulted, record, runShape)
import Hawser.Says (says)
import Hawser.Schema (schemaOf)

-- | A field that may be left out, read as the default when it is. A writer
-- | always writes it.
-- |
-- | ```purescript
-- | optionalOr "retries" _.retries whole 3 "how many tries before giving up"
-- | ```
optionalOr :: forall r a. String -> (r -> a) -> Value a -> a -> String -> Shape r a
optionalOr = defaulted

-- | A record as the value of a field: a JSON object with exactly these
-- | keys. `says` is how a document names it.
recordOf :: forall r. String -> Shape r r -> Value r
recordOf = record Closed

-- | A record that may grow: a JSON object with at least these keys. A
-- | reader takes the fields described and ignores any other, so a writer
-- | can add a field without breaking a reader built before it.
-- |
-- | For a document read across machines that are not updated together.
-- | Where both ends change at once, `recordOf` is the better choice: it
-- | refuses what was not declared, which is how a misspelt key is caught.
openRecordOf :: forall r. String -> Shape r r -> Value r
openRecordOf = record Open

-- | One field, as a document needs it. `default` is the default written as
-- | JSON text, for a field that has one.
type FieldDoc =
  { key :: String
  , says :: String
  , meaning :: String
  , required :: Boolean
  , schema :: Json
  , default :: Maybe String
  }

-- | The fields of a record, in order, for a document.
fieldsOf :: forall r a. Shape r a -> Array FieldDoc
fieldsOf shape = unwrap (runShape documenting shape)
  where
  documenting :: FieldInterpreter r (Const (Array FieldDoc))
  documenting =
    { required: \described -> Const [ { key: described.key, says: says described.value, meaning: described.meaning, required: true, schema: schemaOf described.value, default: Nothing } ]
    , optional: \described -> Const [ { key: described.key, says: says described.value <> ", optional", meaning: described.meaning, required: false, schema: schemaOf described.value, default: Nothing } ]
    , defaulted: \described ->
        let
          written = toText described.value described.default
        in
          Const [ { key: described.key, says: says described.value <> ", optional, default " <> written, meaning: described.meaning, required: false, schema: schemaOf described.value, default: Just written } ]
    }
