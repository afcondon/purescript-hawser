# Hawser

A wire between two programs, described once as a PureScript value.

**Working name, 2026-11-13.** Step 2 of
`docs/kb/plans/wire-declarations.md`. A hawser is the heavy rope that ties
a ship to something else.

## The idea

A message is a name and a list of typed fields. Say that once:

```purescript
wanted :: Message { port :: String, by :: String }
wanted = message "wanted" "To the holder: `by` wants the name." $
  { port: _, by: _ }
    <$> field "port" _.port name "the name"
    <*> field "by" _.by string "the client that wants it"
```

and these are derived from it, not written:

| Derived | Module |
|---|---|
| An encoder | `Hawser.Json.encode`, `Hawser.Osc.encode` |
| A strict decoder | `Hawser.Json.decode`, `Hawser.Osc.decode` |
| An unchecked encoder, for building bad test vectors | `Hawser.Osc.encodeUnchecked` |
| A row of a Markdown table | `Hawser.Document.row` |
| The test cases that follow from the description alone | `Hawser.Json.mechanical`, `Hawser.Osc.mechanical` |

A sum type over several messages is written by hand, so a frame stays an
ordinary constructor that the compiler checks:

```purescript
data FromHub = Wanted { port :: String, by :: String } | ...

encodeFromHub :: FromHub -> Json          -- a total `case`, one line a constructor
encodeFromHub = case _ of
  Wanted m -> J.encode "t" wanted m
  ...

fromHubKinds :: Array (J.Kind FromHub)    -- for reading
fromHubKinds = [ J.kind wanted Wanted, ... ]
```

A constructor missing from the `case` does not compile. One missing from
the list fails a round-trip test.

## Three transports

- **Tagged JSON** (`Hawser.Json`). One object per frame, the tag first,
  then the fields in the order described. Reading is strict: every
  described field, of its type and rule, and no other.
- **Fixed-layout OSC** (`Hawser.Osc`). One bare message per datagram, the
  message's name as the address. The verdict on an arrival is `Accept`,
  `Refuse` with a tag, or `Other`, by the rule `/link/anchor` set.

- **Operations over HTTP** (`Hawser.Http`). An operation is a method, a
  path, query parameters, a body, a reply and its declared failures,
  described with the same applicative. From it: what a client sends
  (`call`), what a server takes it for (`arrive`: `Accept`, `Refuse`,
  `WrongMethod` or `Other`), the answer (`respond`), what a client makes of
  an answer (`outcome`), a table row, and an OpenAPI 3.0 document
  (`Hawser.OpenApi.document`). It opens no socket: a request is plain data.

## Field values

`Hawser.Value`: `string`, `boolean`, `number`, `whole`, `arrayOf`,
`tableOf`, `nullable`, `anyJson`, and `recordOf` and `openRecordOf` (in
`Hawser.Message`; an open record's reader ignores fields it was not told
of, for a document read across machines that are not updated together). A
field of a record is a `field`, or an `optional` one that a writer may
leave out. Each value carries its JSON Schema. `such` adds a rule with a tag and a
phrase; `named` gives a value the name a reader will recognise. `byte`,
`bytes`, `finite` and `notNegative` are built from those.

In OSC, `number` is a binary64 (`d`) and `whole` is a 32-bit integer (`i`).
Strings, arrays, tables and records have no fixed layout, and
`Hawser.Osc.describes` says whether a message can be sent that way.

## What it does not do

- **Scenarios** (after these frames, this connection hears exactly these)
  and **state machines** sit beside a description, not inside it. See
  `music/helm/test/Hub/Cases.purs` and Glassbox.
- **No rule across fields.** `/link/anchor` checks its fields in a stated
  order with a rule that spans them; it has not been described this way.
- **No OSC blobs.**
- **A reply is one type.** An operation's failures are declared and
  checked for shape, but a client gets a failure's body as text; the one
  failure so far that carries data (Amphora's stale move) is read by hand.
- **A document does not list a record's fields.** A table row names a body
  ("content to save"); the fields are in the OpenAPI file and the source.
- **No code is generated for other languages.** Foreign ends replay
  vectors.

## Build and test

```sh
spago test          # JavaScript
beam/check.sh       # purerl: builds, compiles the Erlang, runs Beam.Check on the BEAM
```

The BEAM cannot hold a NaN or an infinity. `Hawser.Bytes.float64FromBytes`
returns `Nothing` for those bit patterns there, and the OSC decoder refuses
the packet with `non-finite-value`, the same verdict JavaScript reaches by
the `finite` rule.

On purerl, `argonaut-core` and `foreign-object` come from
`purescript-backends/purerl-ports`.

## Where it is used

| Wire | Description | Held by |
|---|---|---|
| `/link/peers`, `/clock/origin` | `music/live-coding/binnacle/test/Reference/Described.purs` | Binnacle's vectors, replayed in Rust, Erlang and Python |
| The Helm hub, 19 messages | `music/helm/test/Hub/Protocol.purs` | `make conformance` in Helm |
| The OSC that Diaphus and es9-daemon read, 18 messages | `music/live-coding/binnacle/wires/src/Wires/Daemons.purs` | Binnacle's vectors; Architeuthis encodes with the descriptions themselves, on the BEAM |
| Bosun's `/state`, one document of four records | `ShapedSteer/bosun/protocol/src/Bosun/Protocol/State.purs` | 15 documents read and printed on node and on the BEAM (`beam/conformance.sh`), five of them the answers of running supervisors |
| Amphora's HTTP API, 15 operations | `music/live-coding/amphora/api/src/Amphora/Api.purs` | A 45-step scenario replayed against the real server; an OpenAPI file |

The first two were first written by hand. Each description replaced its hand-written
version without changing a byte of the vector files.
