-- | What a value is called in a document: `string`, `array of byte`,
-- | `whole number, 1 to 16`. An interpreter over `Hawser.Description`.
module Hawser.Says
  ( says
  , saying
  , wordList
  ) where

import Prelude

import Data.Array as Array
import Data.Const (Const(..))
import Data.Maybe (Maybe(..))
import Data.Newtype (unwrap)
import Data.String as String
import Data.Tuple (fst)
import Hawser.Description (Interpreter, Value, interpret)

says :: forall a. Value a -> String
says = interpret saying >>> unwrap

saying :: Interpreter (Const String)
saying =
  { string: Const "string"
  , boolean: Const "true or false"
  , number: Const "number"
  , float32: Const "number"
  , int64: Const "whole number"
  , whole: Const "whole number"
  , anyJson: Const "any JSON"
  , oneOf: \described -> Const (wordList (map fst described.words))
  , nullable: \(Const inner) -> Const (inner <> " or null")
  , arrayOf: \(Const item) -> Const ("array of " <> item)
  , tableOf: \(Const item) -> Const ("table of " <> item)
  , named: \name _ -> Const name
  , rule: \described (Const inner) -> Const (inner <> ", " <> described.says)
  , record: \described -> Const described.says
  }

-- | "`up` or `down`", "`a`, `b` or `c`".
wordList :: Array String -> String
wordList words = case Array.unsnoc (map (\word -> "`" <> word <> "`") words) of
  Nothing -> "no word at all"
  Just { init, last } | Array.null init -> last
  Just { init, last } -> String.joinWith ", " init <> " or " <> last
