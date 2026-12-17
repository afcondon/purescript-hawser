# Hawser

A wire between two programs, described once as a PureScript value.

Step 2 of `docs/kb/plans/wire-declarations.md`. A hawser is the heavy
rope that ties a ship to something else. The name is still a working name:
see "The name" below.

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
| A JSON Schema (OpenAPI 3.0, or 2020-12 for a value or a frame) | `Hawser.Schema` |
| What an old reader would refuse of a new writer | `Hawser.Evolution.unreadable` |

A refused read says where and why: `ports[0].id: missing`,
`holders.sink: not-small (0 to 9)` (`Hawser.Refusal`; from
`Hawser.Value.readText`/`readJson`, inside `Hawser.Json`'s `Malformed`, and
from `Hawser.Osc.explain` for a packet `decode` refuses).

## The description is data

A `Value` is walked by interpreters; every row of the table above is one
(`Hawser.Codec`, `Hawser.Says`, `Hawser.Schema`, the OSC layout,
`Hawser.Evolution`). It is a final encoding: a function from an
`Interpreter` record, one entry per kind of value, to what that
interpreter makes, with the fields of a record as a free applicative. No
GADT and no `unsafeCoerce`, so it is the same on JavaScript and the BEAM.
`Value`, `Shape`, `Message` and `Endpoint` are abstract. To get something
new from descriptions that already exist, write an `Interpreter`:
`Hawser.Description` shows how, and `test/Test/Described.purs` compiles its
example.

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
`tableOf`, `nullable`, `anyJson`, `oneOf` (a closed set of words standing
for the values of a type: a total function gives each its word, the
round-trip law checks the list), and `recordOf` and `openRecordOf` (in
`Hawser.Message`; an open record's reader ignores fields it was not told
of, for a document read across machines that are not updated together). A
field of a record is a `field`, an `optional` one that a writer may leave
out, or an `optionalOr` one read as its default when it is left out (and
always written). `such` adds a rule with a tag and a phrase; `within`,
`notNegative`, `byte` and `bytes` are rules whose limits also reach the
schema; `named` gives a value the name a reader will recognise.

In OSC, `number` is a binary64 (`d`) and `whole` is a 32-bit integer (`i`).
Strings, arrays, tables and records have no fixed layout, and
`Hawser.Osc.describes` says whether a message can be sent that way.

## What it does not do

- **Scenarios** (after these frames, this connection hears exactly these)
  and **state machines** sit beside a description, not inside it. See
  `music/helm/test/Hub/Cases.purs` and Glassbox.
- **No rule across fields.** `/link/anchor` checks its fields in a stated
  order with a rule that spans them; it has not been described this way.
- **No OSC blobs**, no `T`/`F`, no bundles.
- **No tagged union inside a value.** A sum of messages is written by hand
  at the top (above); inside a value there are words (`oneOf`) only.
- **No recursive values.** A description that refers to itself does not
  compile (PureScript is strict); nothing so far needs one.
- **A reply is one type.** An operation's failures are declared and
  checked for shape, but a client gets a failure's body as text; the one
  failure so far that carries data (Amphora's stale move) is read by hand.
- **A document does not list a record's fields.** A table row names a body
  ("content to save"); the fields are in the OpenAPI file and the source.
- **No code is generated for other languages.** Foreign ends replay
  vectors.

## Schema evolution

Hawser has no versions; a wire stays readable by following rules, and
`Hawser.Evolution.unreadable { writer, reader }` lists where a pair of
descriptions breaks them. For tagged JSON:

- **A frame refuses fields it does not know, and so does `recordOf`.** A
  new field in either breaks every reader built before it. To let a record
  grow, make it `openRecordOf` *before* the first reader ships: an open
  reader ignores what it was not told of.
- **A new field a reader requires** breaks every writer built before it.
  Add it as `optional` or `optionalOr` on the reading side first.
- **Never remove or rename a field an old reader requires**, nor change its
  type, nor narrow a rule (a reader's rule is compared by its tag).
  Widening is safe in one direction only: a reader of `number` takes what a
  writer of `whole` writes, not the reverse; a reader that takes `null`
  (`nullable`) takes what a writer without it writes.
- **Words:** a reader refuses a word it does not know, so a new word breaks
  old readers. Teach the readers first, then the writers.
- **A frame's name is its identity**: renaming one is a new message.
- **OSC has a fixed layout**: any change to the address, the fields, their
  types or order is a new message. Add a new address instead.

Swap `writer` and `reader` to ask the other way (does a new reader still
read what old writers wrote).

## Build and test

```sh
spago test          # JavaScript
beam/check.sh       # purerl: builds, compiles the Erlang, runs Beam.Check on the BEAM
```

Both run the same golden corpus (`test/Test/Golden.purs`): 139 lines of
what Hawser writes and decides, frozen in `test/Test/Golden/Expected.purs`
from the code as it was before the description became data. A change to
any wire shows up there as a line that differs. Both also run
`test/Test/Described.purs` (refusal paths, words, defaults, schemas,
evolution, and the round-trip law over every sample); `beam/src/Test` links
to those files.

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

## The name

"Hawser" is free in the PureScript registry, npm, Hackage and Hex, and
taken on crates.io and PyPI by unrelated projects; a Docker agent called
Hawser owns the search results. A registry name is permanent. Decide it
before the first publish (`spago.yaml` has the `publish` block ready, at
0.1.0, and nothing has been published).

## Publishing, not yet done

The package is ready to publish from the root: MIT `LICENSE`, `publish`
block, ranges on every dependency, clean under
`spago build --pedantic-packages`. Two things stand in the way:

- `hawser-fetch` (`fetch/`) shares the repository. The registry publishes
  only a repository's root package, so it needs a repository of its own
  (taking `hawser` by range), or stays unpublished and taken by path.
- On the BEAM, `argonaut-core` and `foreign-object` come from the
  unpublished `purescript-backends/purerl-ports`. A registry release is a
  JavaScript release; purerl users still need those ports.
