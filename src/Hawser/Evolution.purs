-- | Whether a reader built from one description reads what a writer built
-- | from another writes. An interpreter over `Hawser.Description`, run on
-- | two descriptions at once.
-- |
-- | ```purescript
-- | unreadable { writer: wantedV2, reader: wantedV1 }
-- | ```
-- |
-- | lists every place where the old reader may refuse what the new writer
-- | sends: a field it does not know (in a closed record or a frame), a
-- | field it requires that the writer may leave out, a value of another
-- | type, a word it does not know, a `null` it does not take, a rule it
-- | holds that the writer does not promise. An empty list means every frame
-- | the writer can produce, the reader accepts. Swap the two to ask the
-- | other way: whether a new reader still reads what old writers wrote.
-- |
-- | This is about tagged JSON. An OSC message has a fixed layout: any
-- | change to its address, its fields or their order is a new message.
-- |
-- | A rule is compared by its tag: the comparison cannot see inside a test,
-- | so a rule with the same tag on both sides is taken to be the same rule.
module Hawser.Evolution
  ( Change(..)
  , Incompatibility
  , unreadable
  , unreadableValue
  , printIncompatibility
  ) where

import Prelude

import Data.Array as Array
import Data.Const (Const(..))
import Data.Maybe (Maybe(..))
import Data.Newtype (unwrap)
import Data.Tuple (fst)
import Hawser.Description (FieldInterpreter, Interpreter, Message, Openness(..), Shape, Value, interpret, messageName, messageShape, runShape)
import Hawser.Refusal (Step(..), printPath)
import Hawser.Says (saying, wordList)

-- | What a reader may refuse.
data Change
  -- | The frame's name: a reader of one name never reads the other.
  = Renamed { writer :: String, reader :: String }
  -- | The writer writes a field the reader does not know, and the reader
  -- | refuses fields it does not know.
  | UnknownField
  -- | The reader requires a field the writer may leave out, or does not
  -- | write at all.
  | NotAlwaysWritten
  -- | The writer writes a value of a type the reader does not read.
  | Retyped { writer :: String, reader :: String }
  -- | Words the writer may write that the reader does not know.
  | UnknownWords (Array String)
  -- | The writer may write `null` here, and the reader does not take it.
  | MayBeNull
  -- | A rule the reader holds that the writer does not promise: its tag.
  | NewRule String

derive instance Eq Change

type Incompatibility = { at :: Array Step, change :: Change }

printIncompatibility :: Incompatibility -> String
printIncompatibility incompatibility =
  (if Array.null incompatibility.at then "" else printPath incompatibility.at <> ": ") <> case incompatibility.change of
    Renamed names -> "the writer calls it `" <> names.writer <> "`, the reader `" <> names.reader <> "`"
    UnknownField -> "written, and the reader does not know it"
    NotAlwaysWritten -> "required by the reader, and not always written"
    Retyped types -> "written as " <> types.writer <> ", read as " <> types.reader
    UnknownWords words -> "the reader does not know " <> wordList words
    MayBeNull -> "may be written as null, and the reader does not take null"
    NewRule tag -> "the reader holds a rule the writer does not promise: " <> tag

-- | What a reader of one message may refuse of what a writer of another
-- | writes, as tagged JSON frames.
unreadable :: forall w r. { writer :: Message w, reader :: Message r } -> Array Incompatibility
unreadable { writer, reader } =
  (if messageName writer == messageName reader then [] else [ { at: [], change: Renamed { writer: messageName writer, reader: messageName reader } } ])
    <> compareFields [] (fieldsOf (messageShape writer)) Closed (fieldsOf (messageShape reader))

-- | What a reader of one value may refuse of what a writer of another
-- | writes.
unreadableValue :: forall w r. { writer :: Value w, reader :: Value r } -> Array Incompatibility
unreadableValue { writer, reader } = compareTrees [] (treeOf writer) (treeOf reader)

-- ── A description as a tree, for comparing ─────────────────────────────────

data Kind
  = Text
  | Truth
  | Real
  | Integral
  | Anything
  | Words (Array String)
  | Nullable Tree
  | Many Tree
  | Table Tree
  | Fields Openness (Array FieldTree)

data Presence = Required | Sometimes | Always

type FieldTree = { key :: String, presence :: Presence, tree :: Tree }

-- | A kind, what a document calls it, and the tags of its rules.
newtype Tree = Tree { kind :: Kind, says :: String, rules :: Array String }

treeOf :: forall a. Value a -> Tree
treeOf value = unwrap (interpret trees value)

node :: forall a. Kind -> Const String a -> Const Tree a
node kind (Const phrase) = Const (Tree { kind, says: phrase, rules: [] })

saysOf :: forall a. Const Tree a -> Const String a
saysOf (Const (Tree found)) = Const found.says

trees :: Interpreter (Const Tree)
trees =
  { string: node Text saying.string
  , boolean: node Truth saying.boolean
  , number: node Real saying.number
  , float32: node Real saying.float32
  , int64: node Integral saying.int64
  , whole: node Integral saying.whole
  , anyJson: node Anything saying.anyJson
  , oneOf: \described -> node (Words (map fst described.words)) (saying.oneOf described)
  , nullable: \inner -> node (Nullable (unwrap inner)) (saying.nullable (saysOf inner))
  , arrayOf: \item -> node (Many (unwrap item)) (saying.arrayOf (saysOf item))
  , tableOf: \item -> node (Table (unwrap item)) (saying.tableOf (saysOf item))
  , named: \name (Const (Tree inner)) -> Const (Tree inner { says = name })
  , rule: \described (Const (Tree inner)) -> Const (Tree inner { says = unwrap (saying.rule described (Const inner.says)), rules = inner.rules <> [ described.tag ] })
  , record: \described -> node (Fields described.openness (fieldsOf described.shape)) (saying.record described)
  }

fieldsOf :: forall r a. Shape r a -> Array FieldTree
fieldsOf shape = unwrap (runShape listing shape)
  where
  listing :: FieldInterpreter r (Const (Array FieldTree))
  listing =
    { required: \described -> Const [ { key: described.key, presence: Required, tree: treeOf described.value } ]
    , optional: \described -> Const [ { key: described.key, presence: Sometimes, tree: treeOf described.value } ]
    , defaulted: \described -> Const [ { key: described.key, presence: Always, tree: treeOf described.value } ]
    }

-- ── Comparing ──────────────────────────────────────────────────────────────

compareTrees :: Array Step -> Tree -> Tree -> Array Incompatibility
compareTrees at (Tree writer) (Tree reader) =
  kinds <> rules
  where
  problem change = [ { at, change } ]
  rules = Array.filter (\tag -> not (Array.elem tag writer.rules)) reader.rules <#> \tag -> { at, change: NewRule tag }
  retyped = problem (Retyped { writer: writer.says, reader: reader.says })
  kinds = case writer.kind, reader.kind of
    _, Anything -> []
    Nullable inner, Nullable read -> compareTrees at inner read
    Nullable _, _ -> problem MayBeNull <> compareTrees at (unNull writer.kind) (Tree reader)
    written, Nullable read -> compareTrees at (Tree writer { kind = written }) read
    Text, Text -> []
    Truth, Truth -> []
    Real, Real -> []
    Integral, Real -> []
    Integral, Integral -> []
    Words written, Words read -> case Array.filter (\word -> not (Array.elem word read)) written of
      [] -> []
      unknown -> problem (UnknownWords unknown)
    Words _, Text -> []
    Many item, Many read -> compareTrees (at <> [ Index 0 ]) item read
    Table item, Table read -> compareTrees (at <> [ Key "*" ]) item read
    Fields _ written, Fields openness read -> compareFields at written openness read
    _, _ -> retyped
  unNull = case _ of
    Nullable inner -> inner
    other -> Tree writer { kind = other }

compareFields :: Array Step -> Array FieldTree -> Openness -> Array FieldTree -> Array Incompatibility
compareFields at written openness read =
  Array.concatMap writtenField written <> Array.concatMap readField read
  where
  writtenField field = case Array.find (\candidate -> candidate.key == field.key) read of
    Nothing | openness == Closed -> [ { at: at <> [ Key field.key ], change: UnknownField } ]
    Nothing -> []
    Just found -> compareTrees (at <> [ Key field.key ]) field.tree found.tree
  readField field = case field.presence, Array.find (\candidate -> candidate.key == field.key) written of
    Required, Nothing -> [ { at: at <> [ Key field.key ], change: NotAlwaysWritten } ]
    Required, Just { presence: Sometimes } -> [ { at: at <> [ Key field.key ], change: NotAlwaysWritten } ]
    _, _ -> []
