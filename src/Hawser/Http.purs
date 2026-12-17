-- | Operations over HTTP: a method, a path, query parameters, a body, a
-- | reply, and the failures it may answer with, described once.
-- |
-- | The request is described as the fields of a record are, with an
-- | applicative, in the order the path is written:
-- |
-- | ```purescript
-- | getContent :: Endpoint { hash :: String } Content
-- | getContent = endpoint "getContent" "One piece of content, by its hash." Get
-- |   ({ hash: _ } <$> (literal "content" *> capture "hash" _.hash "the content's hash"))
-- |   (json content)
-- |   [ failure 404 "no content has that hash" problem ]
-- | ```
-- |
-- | From that one value: what a client sends (`call`), what a server takes
-- | it for (`arrive`), what the server answers (`respond`), what the client
-- | makes of the answer (`outcome`), and a first-order `Operation` that
-- | `Hawser.OpenApi` and a document table are made from.
-- |
-- | Nothing here opens a socket. A `Wire` is a request as plain data, with
-- | the path already split and nothing percent-encoded; `target` writes the
-- | request line's path and query for a client that needs one string.
module Hawser.Http
  ( Method(..)
  , methodName
  , Wire
  , Request
  , Part(..)
  , Param
  , literal
  , capture
  , rest
  , param
  , optionalParam
  , body
  , Reply
  , json
  , text
  , Failure
  , failure
  , Endpoint
  , endpoint
  , endpointName
  , endpointMeaning
  , endpointMethod
  , call
  , target
  , Arrival(..)
  , arrive
  , Answer
  , respond
  , Handler
  , handle
  , Routed(..)
  , dispatch
  , Outcome(..)
  , outcome
  , Operation
  , operation
  , row
  , percentEncode
  , percentDecode
  ) where

import Prelude

import Control.Alt ((<|>))
import Data.Argonaut.Core (Json)
import Data.Argonaut.Core as Json
import Data.Argonaut.Parser (jsonParser)
import Data.Array as Array
import Data.Char (fromCharCode, toCharCode)
import Data.Either (Either(..), hush)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..))
import Data.String as String
import Data.String.CodeUnits (fromCharArray, toCharArray)
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Foreign.Object as Object
import Hawser.Bytes (utf8FromBytes, utf8ToBytes)
import Hawser.Codec (check, readJson, readText, writeJson)
import Hawser.Refusal (Refusal, printRefusal, reasonOf)
import Hawser.Refusal as Refusal
import Hawser.Says (says)
import Hawser.Schema (schemaOf)
import Hawser.Value (Broken, Value)

data Method = Get | Post | Delete

derive instance Eq Method

methodName :: Method -> String
methodName = case _ of
  Get -> "GET"
  Post -> "POST"
  Delete -> "DELETE"

-- | A request as plain data. The path is its segments, the query its pairs
-- | in order, and nothing is percent-encoded. An empty `body` is no body.
type Wire =
  { method :: String
  , path :: Array String
  , query :: Array (Tuple String String)
  , body :: String
  }

-- | A parameter, in the path or the query, for a document.
type Param = { name :: String, meaning :: String, required :: Boolean }

-- | One part of a path.
data Part
  = Literal String
  -- | One segment, whatever it holds.
  | Capture Param
  -- | Every remaining segment, joined with `/`. Last in a path.
  | Rest Param

-- | Why a request is not this operation's.
data Miss
  -- | Another path.
  = Elsewhere
  -- | This path, and something is missing or wrong. The sentence says what.
  | Unusable String

type Reading = { path :: Array String, query :: Array (Tuple String String), body :: String }

type Written = { path :: Array String, query :: Array (Tuple String String), body :: Maybe Json }

-- | Some of what a request of record `r` carries, yielding an `a` when
-- | read. A whole request is a `Request r r`.
newtype Request r a = Request
  { parts :: Array Part
  , params :: Array Param
  , body :: Maybe { says :: String, schema :: Json }
  , write :: r -> Written
  -- | Reads from the front of the path, and says what is left of it.
  , read :: Reading -> Either Miss { value :: a, path :: Array String }
  , check :: r -> Maybe Broken
  }

instance Functor (Request r) where
  map f (Request request) = Request request
    { read = \reading -> request.read reading <#> \got -> { value: f got.value, path: got.path } }

instance Apply (Request r) where
  apply (Request first) (Request second) = Request
    { parts: first.parts <> second.parts
    , params: first.params <> second.params
    , body: first.body <|> second.body
    , write: \record ->
        let
          one = first.write record
          two = second.write record
        in
          { path: one.path <> two.path, query: one.query <> two.query, body: one.body <|> two.body }
    , read: \reading -> do
        function <- first.read reading
        argument <- second.read reading { path = function.path }
        pure { value: function.value argument.value, path: argument.path }
    , check: \record -> first.check record <|> second.check record
    }

instance Applicative (Request r) where
  pure value = Request
    { parts: []
    , params: []
    , body: Nothing
    , write: const { path: [], query: [], body: Nothing }
    , read: \reading -> Right { value, path: reading.path }
    , check: const Nothing
    }

-- | A fixed segment of the path. Put it before what follows with `*>`.
literal :: forall r. String -> Request r Unit
literal segment = Request
  { parts: [ Literal segment ]
  , params: []
  , body: Nothing
  , write: const { path: [ segment ], query: [], body: Nothing }
  , read: \reading -> case Array.uncons reading.path of
      Just { head, tail } | head == segment -> Right { value: unit, path: tail }
      _ -> Left Elsewhere
  , check: const Nothing
  }

-- | One segment of the path, taken as it is.
capture :: forall r. String -> (r -> String) -> String -> Request r String
capture name get meaning = Request
  { parts: [ Capture { name, meaning, required: true } ]
  , params: []
  , body: Nothing
  , write: \record -> { path: [ get record ], query: [], body: Nothing }
  , read: \reading -> case Array.uncons reading.path of
      Just { head, tail } | head /= "" -> Right { value: head, path: tail }
      _ -> Left Elsewhere
  , check: \record -> if get record == "" then Just { tag: "empty-" <> name, says: name <> " is empty" } else Nothing
  }

-- | Every remaining segment of the path, as one string with `/` between
-- | them: a name that may itself contain `/`. At least one segment.
rest :: forall r. String -> (r -> String) -> String -> Request r String
rest name get meaning = Request
  { parts: [ Rest { name, meaning, required: true } ]
  , params: []
  , body: Nothing
  , write: \record -> { path: String.split (Pattern "/") (get record), query: [], body: Nothing }
  , read: \reading ->
      if Array.null (Array.filter (_ /= "") reading.path) then Left (Unusable ("the path needs a " <> name))
      else Right { value: String.joinWith "/" reading.path, path: [] }
  , check: \record -> if get record == "" then Just { tag: "empty-" <> name, says: name <> " is empty" } else Nothing
  }

lookupQuery :: String -> Array (Tuple String String) -> Maybe String
lookupQuery name query = case Array.find (\(Tuple key _) -> key == name) query of
  -- An empty value is as good as none.
  Just (Tuple _ value) | value /= "" -> Just value
  _ -> Nothing

-- | A query parameter that must be given.
param :: forall r. String -> (r -> String) -> String -> Request r String
param name get meaning = Request
  { parts: []
  , params: [ { name, meaning, required: true } ]
  , body: Nothing
  , write: \record -> { path: [], query: [ Tuple name (get record) ], body: Nothing }
  , read: \reading -> case lookupQuery name reading.query of
      Just value -> Right { value, path: reading.path }
      Nothing -> Left (Unusable ("needs ?" <> name <> "="))
  , check: \record -> if get record == "" then Just { tag: "empty-" <> name, says: name <> " is empty" } else Nothing
  }

-- | A query parameter that may be left out. Left out, and given empty, are
-- | the same.
optionalParam :: forall r. String -> (r -> Maybe String) -> String -> Request r (Maybe String)
optionalParam name get meaning = Request
  { parts: []
  , params: [ { name, meaning, required: false } ]
  , body: Nothing
  , write: \record ->
      { path: []
      , query: case get record of
          Just value | value /= "" -> [ Tuple name value ]
          _ -> []
      , body: Nothing
      }
  , read: \reading -> Right { value: lookupQuery name reading.query, path: reading.path }
  , check: const Nothing
  }

-- | The body, as JSON.
body :: forall r b. (r -> b) -> Value b -> Request r b
body get value = Request
  { parts: []
  , params: []
  , body: Just { says: says value, schema: schemaOf value }
  , write: \record -> { path: [], query: [], body: Just (writeJson value (get record)) }
  , read: \reading -> case jsonParser reading.body of
      Left _ -> Left (Unusable "the body is not JSON")
      Right parsed -> case readJson value parsed of
        Left refused -> Left (Unusable (bodySentence refused))
        Right read -> Right { value: read, path: reading.path }
  , check: get >>> check value >>> map brokenOf
  }
  where
  bodySentence refused = case reasonOf refused of
    Refusal.Breaks rule | Array.null (Refusal.pathOf refused) -> rule.says
    _ -> "the body is not a " <> says value <> ": " <> printRefusal refused

-- | The rule a refusal names, as a request's check gives it.
brokenOf :: Refusal -> Broken
brokenOf refused = { tag: Refusal.refusalTag refused, says: printRefusal refused }

-- | What a successful answer carries.
newtype Reply a = Reply
  { says :: String
  , contentType :: String
  , schema :: Json
  , write :: a -> String
  , read :: String -> Maybe a
  }

json :: forall a. Value a -> Reply a
json value = Reply
  { says: says value
  , contentType: "application/json"
  , schema: schemaOf value
  , write: writeJson value >>> Json.stringify
  , read: readText value >>> hush
  }

-- | Exactly this text, and nothing to learn from it.
text :: String -> Reply Unit
text exactly = Reply
  { says: "the text `" <> exactly <> "`"
  , contentType: "text/plain"
  , schema: Json.fromObject (Object.singleton "type" (Json.fromString "string"))
  , write: const exactly
  , read: \replied -> if replied == exactly then Just unit else Nothing
  }

-- | An answer that is not success: its status, when it is given, and what
-- | its body is.
type Failure =
  { status :: Int
  , meaning :: String
  , says :: String
  , schema :: Json
  -- | Whether a body is of the described shape.
  , accepts :: String -> Boolean
  }

failure :: forall e. Int -> String -> Value e -> Failure
failure status meaning value =
  { status
  , meaning
  , says: says value
  , schema: schemaOf value
  , accepts: \replied -> case readText value replied of
      Right _ -> true
      Left _ -> false
  }

newtype Endpoint request reply = Endpoint
  { name :: String
  , meaning :: String
  , method :: Method
  , request :: Request request request
  , reply :: Reply reply
  , failures :: Array Failure
  }

-- | A name for programs (`getContent`), a sentence for people, and the
-- | rest.
endpoint
  :: forall request reply
   . String
  -> String
  -> Method
  -> Request request request
  -> Reply reply
  -> Array Failure
  -> Endpoint request reply
endpoint name meaning method request reply failures = Endpoint { name, meaning, method, request, reply, failures }

-- | Its name for programs, such as `getContent`.
endpointName :: forall request reply. Endpoint request reply -> String
endpointName (Endpoint described) = described.name

endpointMeaning :: forall request reply. Endpoint request reply -> String
endpointMeaning (Endpoint described) = described.meaning

endpointMethod :: forall request reply. Endpoint request reply -> Method
endpointMethod (Endpoint described) = described.method

-- | What a client sends. The `Left` is the tag of the rule the request
-- | breaks; a client sends nothing then.
call :: forall request reply. Endpoint request reply -> request -> Either String Wire
call (Endpoint { method, request: Request request }) record = case request.check record of
  Just broken -> Left broken.tag
  Nothing ->
    let
      written = request.write record
    in
      Right
        { method: methodName method
        , path: written.path
        , query: written.query
        , body: case written.body of
            Just payload -> Json.stringify payload
            Nothing -> ""
        }

-- | The path and query of a request, percent-encoded, as one string.
target :: Wire -> String
target wire =
  "/" <> String.joinWith "/" (map percentEncode wire.path)
    <> (if Array.null wire.query then "" else "?")
    <> String.joinWith "&" (wire.query <#> \(Tuple key value) -> percentEncode key <> "=" <> percentEncode value)

-- | What a server takes a request for, as one operation.
data Arrival a
  = Accept a
  -- | This operation, and not usable: answer 400 with the sentence.
  | Refuse String
  -- | This operation's path under another method. If no operation accepts
  -- | it, answer 405.
  | WrongMethod
  -- | Another operation's, or nobody's.
  | Other

derive instance Eq a => Eq (Arrival a)
derive instance Functor Arrival

arrive :: forall request reply. Endpoint request reply -> Wire -> Arrival request
arrive (Endpoint { method, request: Request request }) wire =
  case request.read { path: wire.path, query: wire.query, body: wire.body } of
    Left Elsewhere -> Other
    Right { path } | not (Array.null path) -> Other
    _ | wire.method /= methodName method -> WrongMethod
    Left (Unusable why) -> Refuse why
    Right { value } -> case request.check value of
      Just broken -> Refuse broken.says
      Nothing -> Accept value

type Answer = { status :: Int, contentType :: String, body :: String }

-- | The answer for success.
respond :: forall request reply. Endpoint request reply -> reply -> Answer
respond (Endpoint { reply: Reply reply }) value =
  { status: 200, contentType: reply.contentType, body: reply.write value }

-- | One operation as a server carries it out: what it takes a request for,
-- | and, if the request is its own, the answer still to be worked out.
type Handler m = Wire -> Arrival (m Answer)

-- | Carry out an operation. The work is given the request as described and
-- | gives back the reply, or an answer of its own for a failure.
handle :: forall request reply m. Functor m => Endpoint request reply -> (request -> m (Either Answer reply)) -> Handler m
handle described work wire = arrive described wire <#> \request ->
  work request <#> case _ of
    Right reply -> respond described reply
    Left answer -> answer

-- | What a server does with a request, given every operation it has.
data Routed m
  -- | An operation took it.
  = Run (m Answer)
  -- | It is an operation's, and not usable: answer 400 with the sentence.
  | Unusable400 String
  -- | Its path is an operation's, under a method none of them has: 405.
  | NoSuchMethod
  -- | Its path is nobody's: 404.
  | Nowhere

-- | The first operation that accepts the request; failing that, the first
-- | that says the request is its own and unusable; failing that, whether
-- | any knows the path at all.
dispatch :: forall m. Array (Handler m) -> Wire -> Routed m
dispatch handlers wire =
  let
    arrivals = handlers <#> \handler -> handler wire
  in
    case Array.findMap accepted arrivals, Array.findMap refused arrivals of
      Just work, _ -> Run work
      _, Just why -> Unusable400 why
      _, _ -> if Array.any wrongMethod arrivals then NoSuchMethod else Nowhere
  where
  accepted = case _ of
    Accept work -> Just work
    _ -> Nothing
  refused = case _ of
    Refuse why -> Just why
    _ -> Nothing
  wrongMethod = case _ of
    WrongMethod -> true
    _ -> false

-- | What a client makes of an answer.
data Outcome a
  = Replied a
  -- | A failure the operation declares, with its body.
  | Failed Int String
  -- | Nothing the operation declares: an undeclared status, or a body that
  -- | is not of the declared shape.
  | Undeclared Int String

derive instance Eq a => Eq (Outcome a)

outcome :: forall request reply. Endpoint request reply -> Int -> String -> Outcome reply
outcome (Endpoint { reply: Reply reply, failures }) status replied =
  if status == 200 then case reply.read replied of
    Just value -> Replied value
    Nothing -> Undeclared status replied
  else case Array.find (\declared -> declared.status == status && declared.accepts replied) failures of
    Just _ -> Failed status replied
    Nothing -> Undeclared status replied

-- | An operation as plain data, for an OpenAPI document and a table.
type Operation =
  { name :: String
  , meaning :: String
  , method :: String
  -- | `/content/{hash}`
  , template :: String
  , pathParams :: Array Param
  -- | Whether the last path parameter takes every remaining segment.
  , restParam :: Maybe String
  , queryParams :: Array Param
  , body :: Maybe { says :: String, schema :: Json }
  , reply :: { says :: String, contentType :: String, schema :: Json }
  , failures :: Array { status :: Int, meaning :: String, says :: String, schema :: Json }
  -- | Whether an answer (a status and a body) is one the operation
  -- | declares: its success, read strictly, or one of its failures.
  , declares :: Int -> String -> Boolean
  -- | Whether a request is this operation's and usable.
  , accepts :: Wire -> Boolean
  }

operation :: forall request reply. Endpoint request reply -> Operation
operation whole@(Endpoint { name, meaning, method, request: Request request, reply: Reply reply, failures }) =
  { name
  , declares: \status replied -> case outcome whole status replied of
      Undeclared _ _ -> false
      _ -> true
  , accepts: \wire -> case arrive whole wire of
      Accept _ -> true
      _ -> false
  , meaning
  , method: methodName method
  , template: "/" <> String.joinWith "/"
      ( request.parts <#> case _ of
          Literal segment -> segment
          Capture described -> "{" <> described.name <> "}"
          Rest described -> "{" <> described.name <> "}"
      )
  , pathParams: Array.mapMaybe
      ( case _ of
          Literal _ -> Nothing
          Capture described -> Just described
          Rest described -> Just described
      )
      request.parts
  , restParam: Array.findMap
      ( case _ of
          Rest described -> Just described.name
          _ -> Nothing
      )
      request.parts
  , queryParams: request.params
  , body: request.body
  , reply: { says: reply.says, contentType: reply.contentType, schema: reply.schema }
  , failures: failures <#> \declared -> { status: declared.status, meaning: declared.meaning, says: declared.says, schema: declared.schema }
  }

-- | A row for a Markdown table: method and path, what is sent, what comes
-- | back, the failures, the meaning.
row :: Operation -> String
row described =
  "| `" <> described.name <> "` | `" <> described.method <> " " <> described.template <> query <> "` | "
    <> fromMaybe "" (described.body <#> _.says)
    <> " | "
    <> described.reply.says
    <> " | "
    <> String.joinWith "; " (described.failures <#> \declared -> show declared.status <> " " <> declared.meaning)
    <> " | "
    <> described.meaning
    <> " |"
  where
  query =
    if Array.null described.queryParams then ""
    else "?" <> String.joinWith "&" (described.queryParams <#> \parameter -> parameter.name <> "=" <> (if parameter.required then "…" else "[…]"))

-- ── Percent-encoding ───────────────────────────────────────────────────────

-- | Every byte of the UTF-8 that is not a letter, a digit or one of `-._~`
-- | as `%XX`. A `/` is encoded: this is for one segment or one value.
percentEncode :: String -> String
percentEncode = utf8ToBytes >>> map encodeByte >>> String.joinWith ""
  where
  encodeByte byte =
    if unreserved byte then fromCharArray [ character byte ]
    else "%" <> fromCharArray [ hexDigit (byte / 16), hexDigit (byte `mod` 16) ]
  unreserved byte =
    (byte >= 48 && byte <= 57) || (byte >= 65 && byte <= 90) || (byte >= 97 && byte <= 122)
      || byte == 45
      || byte == 46
      || byte == 95
      || byte == 126
  hexDigit value = character (if value < 10 then 48 + value else 55 + value)

character :: Int -> Char
character code = fromMaybe ' ' (fromCharCode code)

-- | The reverse. `Nothing` for a `%` without two hex digits after it, or
-- | bytes that are not UTF-8. A `+` is itself, not a space.
percentDecode :: String -> Maybe String
percentDecode encoded = bytesOf (map toCharCode (toCharArray encoded)) >>= utf8FromBytes
  where
  bytesOf codes = case Array.uncons codes of
    Nothing -> Just []
    Just { head: 37, tail } -> do
      digits <- traverse hexValue (Array.take 2 tail)
      case digits of
        [ high, low ] -> Array.cons (high * 16 + low) <$> bytesOf (Array.drop 2 tail)
        _ -> Nothing
    -- A character above ASCII, written without encoding: its own UTF-8.
    Just { head, tail } | head > 127 -> append (utf8ToBytes (fromCharArray [ character head ])) <$> bytesOf tail
    Just { head, tail } -> Array.cons head <$> bytesOf tail
  hexValue code
    | code >= 48 && code <= 57 = Just (code - 48)
    | code >= 65 && code <= 70 = Just (code - 55)
    | code >= 97 && code <= 102 = Just (code - 87)
    | otherwise = Nothing
