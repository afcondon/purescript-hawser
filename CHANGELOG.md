# Changelog

## 0.1.1

No change to the `hawser` package's code.

- `hawser-fetch` left this repository for its own,
  `afcondon/purescript-hawser-fetch`, with its history.
- README: where it is used names projects and modules, not paths.

## 0.1.0

The first version meant for the registry. Against the unpublished Hawser
of 2026-11-16 (67366c0), what takers write against:

### Breaking

- `Value`, `Shape`, `Message` and `Http.Endpoint` are abstract. Use
  `messageName`, `messageMeaning`, `messageShape`, `fieldsOf`,
  `endpointName`, `endpointMeaning`, `endpointMethod`, and the interpreters
  `writeJson`, `readJson`, `readText`, `check`, `says`, `schemaOf`,
  `Hawser.Codec.readFields`.
- `Hawser.Value.fixed` and `Layout`, and `Hawser.Message.OscShape`, are
  gone: OSC layouts belong to `Hawser.Osc`.
- `Json.Kind` and `Osc.Kind` are abstract; `Osc.kindName`, `kindTags`,
  `kindRow` join `Json.kindName`, `kindRow`.
- A refused read is a `Hawser.Refusal.Refusal` (a path and a reason), not
  a string: `Json.decodeFields`, and `Json.Failure`'s `Malformed`.
- A rule's limits reach the schema: `within`, `notNegative`, `byte` and
  `bytes` add `minimum`, `maximum`, `minItems`. An OpenAPI document made
  from a description with them changes accordingly.

Unchanged: every byte on every wire, every accept/refuse verdict and every
OSC refusal tag, on JavaScript and on the BEAM (held by the golden corpus).

### Added

- `Hawser.Description`: the description as data, and how to write an
  interpreter.
- `Hawser.Refusal`; `Osc.explain`.
- `oneOf` (words), `optionalOr` (defaults).
- `Hawser.Schema`: JSON Schema 2020-12 for a value (`document`) and a
  frame (`frame`), beside OpenAPI 3.0 (`schemaOf`).
- `Hawser.Evolution.unreadable`: what a reader may refuse of a writer.
