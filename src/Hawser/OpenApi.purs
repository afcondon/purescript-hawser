-- | An OpenAPI 3.0 document, made from described operations.
-- |
-- | This is for clients written in other languages and for the standard
-- | tools (validators, viewers, client generators). It says less than the
-- | description does: a rule's limits are in the schema (`minimum`,
-- | `maximum`, `minItems`), but a rule that is only a test (`such`) appears
-- | only in a field's sentence, and a path parameter that takes every remaining segment
-- | (`Hawser.Http.rest`) is written as an ordinary one with a note, because
-- | OpenAPI has no way to say it.
module Hawser.OpenApi
  ( Info
  , document
  ) where

import Prelude

import Data.Argonaut.Core (Json)
import Data.Argonaut.Core as Json
import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.String as String
import Data.Tuple (Tuple(..))
import Foreign.Object as Object
import Hawser.Http (Operation, Param)

type Info =
  { title :: String
  , version :: String
  , description :: String
  -- | Where the service is, such as `http://localhost:3024`.
  , server :: String
  -- | The licence's SPDX name, such as `MIT`.
  , license :: String
  }

object :: Array (Tuple String Json) -> Json
object = Object.fromFoldable >>> Json.fromObject

string :: String -> Json
string = Json.fromString

document :: Info -> Array Operation -> Json
document info operations = object
  [ Tuple "openapi" (string "3.0.3")
  , Tuple "info" $ object
      [ Tuple "title" (string info.title)
      , Tuple "version" (string info.version)
      , Tuple "description" (string info.description)
      , Tuple "license" (object [ Tuple "name" (string info.license) ])
      ]
  -- Nothing described here asks who is calling. Said, so that a reader does
  -- not have to infer it from a silence.
  , Tuple "security" (Json.fromArray [])
  , Tuple "servers" (Json.fromArray [ object [ Tuple "url" (string info.server) ] ])
  , Tuple "paths" $ object
      ( templates <#> \template ->
          Tuple template (object (Array.filter (\described -> described.template == template) operations <#> \described -> Tuple (String.toLower described.method) (operationObject described)))
      )
  ]
  where
  templates = Array.nub (map _.template operations)

operationObject :: Operation -> Json
operationObject described = object
  ( [ Tuple "operationId" (string described.name)
    , Tuple "summary" (string described.meaning)
    , Tuple "parameters" $ Json.fromArray
        ( map (parameter "path" described.restParam) described.pathParams
            <> map (parameter "query" Nothing) described.queryParams
        )
    ]
      <> requestBody
      <>
        [ Tuple "responses" $ object
            ( [ Tuple "200" (response described.reply.says described.reply.contentType described.reply.schema) ]
                <> (statuses <#> \status -> Tuple (show status) (failures status))
            )
        ]
  )
  where
  requestBody = case described.body of
    Nothing -> []
    Just payload ->
      [ Tuple "requestBody" $ object
          [ Tuple "required" (Json.fromBoolean true)
          , Tuple "description" (string payload.says)
          , Tuple "content" (object [ Tuple "application/json" (object [ Tuple "schema" payload.schema ]) ])
          ]
      ]
  statuses = Array.nub (map _.status described.failures)
  -- A status may be answered for more than one reason, each with a body
  -- of its own shape: say every reason, and any of the shapes.
  failures status =
    let
      declared = Array.filter (\candidate -> candidate.status == status) described.failures
      schemas = Array.nubByEq (\first second -> Json.stringify first == Json.stringify second) (map _.schema declared)
    in
      response (String.joinWith "; or " (map _.meaning declared)) "application/json" case schemas of
        [ only ] -> only
        several -> object [ Tuple "oneOf" (Json.fromArray several) ]

response :: String -> String -> Json -> Json
response description contentType schema = object
  [ Tuple "description" (string description)
  , Tuple "content" (object [ Tuple contentType (object [ Tuple "schema" schema ]) ])
  ]

parameter :: String -> Maybe String -> Param -> Json
parameter place restParam described = object
  [ Tuple "name" (string described.name)
  , Tuple "in" (string place)
  , Tuple "required" (Json.fromBoolean described.required)
  , Tuple "description" $ string
      ( described.meaning <>
          if restParam == Just described.name then " (takes every remaining segment of the path: it may contain `/`, which is not to be percent-encoded)"
          else ""
      )
  , Tuple "schema" (object [ Tuple "type" (string "string") ])
  ]
