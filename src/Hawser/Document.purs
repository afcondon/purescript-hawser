-- | A message, said for people: rows of a Markdown table.
module Hawser.Document
  ( fieldsCell
  , row
  , table
  , tableWith
  , afterFirstCell
  ) where

import Prelude

import Data.Maybe (Maybe(..))
import Data.String (Pattern(..))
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

-- | A table with any headings.
tableWith :: Array String -> Array String -> String
tableWith headings rows =
  String.joinWith "\n"
    ( [ "| " <> String.joinWith " | " headings <> " |"
      , "|" <> String.joinWith "|" (map (const "---") headings) <> "|"
      ] <> rows
    )

-- | A row without its first cell: what follows the second `|`, from that
-- | bar on. For adding a column after the name.
afterFirstCell :: String -> String
afterFirstCell line = case String.indexOf (Pattern " | ") line of
  Just at -> String.drop (at + 1) line
  Nothing -> line
