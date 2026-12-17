-- | Why a value was not read: where, and what was wrong there.
-- |
-- | A `Refusal` is a path into the value (keys of records and tables,
-- | indexes of arrays, from the outside in) and a `Reason`. Every reason has
-- | a tag for programs to count (`refusalTag`) and a sentence for people
-- | (`printRefusal`):
-- |
-- | ```
-- | ports[0].id: missing
-- | holders.sink: not-small (0 to 9)
-- | delay: expected number
-- | ```
module Hawser.Refusal
  ( Step(..)
  , Reason(..)
  , Refusal(..)
  , refusal
  , within
  , pathOf
  , reasonOf
  , refusalTag
  , reasonTag
  , printPath
  , printReason
  , printRefusal
  ) where

import Prelude

import Data.Argonaut.Core as Json
import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits (toCharArray)
import Data.String as String

-- | One step into a value: a key of a record or a table, or an index of an
-- | array.
data Step
  = Key String
  | Index Int

derive instance Eq Step
derive instance Ord Step

instance Show Step where
  show = case _ of
    Key key -> "(Key " <> show key <> ")"
    Index index -> "(Index " <> show index <> ")"

data Reason
  -- | Text that is not JSON; the parser's sentence.
  = NotJson String
  -- | A required field is not there.
  | Missing
  -- | A field that was not described, in a record that refuses those.
  | Undeclared
  -- | A value of another type. Says what was expected, as a document
  -- | names it: `whole number`, `array of string`.
  | Expected String
  -- | A rule the value breaks: its tag and its phrase.
  | Breaks { tag :: String, says :: String }
  -- | OSC: bytes that are not a value this runtime can hold. The tag.
  | Unreadable String
  -- | OSC: a packet that is not laid out as described (`wrong-type-tags`,
  -- | `wrong-length`). The tag.
  | Misframed String

derive instance Eq Reason

instance Show Reason where
  show = case _ of
    NotJson why -> "(NotJson " <> show why <> ")"
    Missing -> "Missing"
    Undeclared -> "Undeclared"
    Expected says -> "(Expected " <> show says <> ")"
    Breaks broken -> "(Breaks " <> show broken <> ")"
    Unreadable tag -> "(Unreadable " <> show tag <> ")"
    Misframed tag -> "(Misframed " <> show tag <> ")"

-- | Where, from the outside in, and why.
data Refusal = Refusal (Array Step) Reason

derive instance Eq Refusal

instance Show Refusal where
  show (Refusal path reason) = "(Refusal " <> show path <> " " <> show reason <> ")"

-- | A refusal of the value itself, not of something inside it.
refusal :: Reason -> Refusal
refusal = Refusal []

-- | The same refusal, one step further in: how a record says which of its
-- | fields was refused.
within :: Step -> Refusal -> Refusal
within step (Refusal path reason) = Refusal (Array.cons step path) reason

pathOf :: Refusal -> Array Step
pathOf (Refusal path _) = path

reasonOf :: Refusal -> Reason
reasonOf (Refusal _ reason) = reason

-- | A short tag for programs: a rule's own tag, or one of `not-json`,
-- | `missing`, `undeclared`, `wrong-type`, or an OSC tag.
reasonTag :: Reason -> String
reasonTag = case _ of
  NotJson _ -> "not-json"
  Missing -> "missing"
  Undeclared -> "undeclared"
  Expected _ -> "wrong-type"
  Breaks broken -> broken.tag
  Unreadable tag -> tag
  Misframed tag -> tag

refusalTag :: Refusal -> String
refusalTag = reasonOf >>> reasonTag

printReason :: Reason -> String
printReason = case _ of
  NotJson why -> "not JSON: " <> why
  Missing -> "missing"
  Undeclared -> "not described"
  Expected says -> "expected " <> says
  Breaks broken -> broken.tag <> " (" <> broken.says <> ")"
  Unreadable tag -> "unreadable (" <> tag <> ")"
  Misframed tag -> tag

-- | `ports[0].id`, `holders["a b"]`. Empty for the value itself.
printPath :: Array Step -> String
printPath = Array.mapWithIndex printStep >>> String.joinWith ""
  where
  printStep at = case _ of
    Index index -> "[" <> show index <> "]"
    Key key
      | plain key -> (if at == 0 then "" else ".") <> key
      | otherwise -> "[" <> Json.stringify (Json.fromString key) <> "]"
  plain key = case Array.uncons (toCharArray key) of
    Nothing -> false
    Just { head, tail } -> letter head && Array.all (\character -> letter character || digit character || character == '-') tail
  letter character = (character >= 'a' && character <= 'z') || (character >= 'A' && character <= 'Z') || character == '_'
  digit character = character >= '0' && character <= '9'

-- | `ports[0].id: missing`, or the reason alone for the value itself.
printRefusal :: Refusal -> String
printRefusal (Refusal path reason) =
  if Array.null path then printReason reason
  else printPath path <> ": " <> printReason reason
