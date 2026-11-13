-- | A message, said for people: rows of a Markdown table.
module Hawser.Document
  ( fieldsCell
  , row
  , table
  ) where

import Prelude

import Data.String as String
import Hawser.Message (Message(..), Shape(..))

-- | "`port` name, `by` string".
fieldsCell :: forall r. Message r -> String
fieldsCell (Message { shape: Shape shape }) =
  String.joinWith "; " (shape.fields <#> \field -> "`" <> field.key <> "` " <> field.says)

-- | One row: the name, the fields, the meaning.
row :: forall r. Message r -> String
row described@(Message { name, meaning }) =
  "| `" <> name <> "` | " <> fieldsCell described <> " | " <> meaning <> " |"

-- | A table under a heading for its first column.
table :: String -> Array String -> String
table nameHeading rows =
  String.joinWith "\n" ([ "| " <> nameHeading <> " | Fields | Meaning |", "|---|---|---|" ] <> rows)
