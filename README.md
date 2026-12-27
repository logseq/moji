# Moji

Moji is an OCaml library for immutable Unicode 17.0.0 text.
On Native, `Moji.t` is a validated UTF-8 OCaml string. On Melange, it is a
well-formed JavaScript string. Both targets validate and reuse valid host
strings and return them directly without transcoding. Text does not retain a
scalar array. Normalization and casing can use temporary scalar buffers;
indexes and mapped searches keep coordinate data separately.

## Agent guide: choose the boundary first

From a checkout, install only the package for your target:

| Target | Install | Dune |
|---|---|---|
| Native | `opam install ./moji.opam` | `(libraries moji)` |
| Melange | `opam install ./moji-melange.opam` | `(libraries moji-melange)` |

Both expose `Moji`. Native does not require Melange. Use `opam install .` for both.
If upgrading, replace `moji.melange` with `moji-melange` in Dune.

Decode once at the input boundary, work with immutable `Moji.t`, and export
only at the boundary. After `open Moji`, choose by **input type**:

| Input | Strict reader | Writer |
|---|---|---|
| UTF-8 `bytes` on either target | `Utf8.decode` | `Utf8.encode` |
| UTF-16 `int array` on either target | `Utf16.of_units` | `Utf16.to_units` |
| Native OCaml `string` only | `Utf8.of_string` | `Utf8.to_string` |
| Melange JavaScript `string` only | `Utf16.of_js_string` | `Utf16.to_js_string` |

Keep host string adapters out of shared code. If a JS string holds packed
bytes, unpack them according to the protocol before calling `Utf8.decode`.
Moji cannot infer the encoding.

Strict readers return a result. Report malformed UTF-8 in bytes and malformed
UTF-16 in code units, not characters. Use the corresponding `_lossy` reader
only if replacing invalid input with U+FFFD is acceptable. Decoding preserves
the BOM, whitespace and line endings. Call `Utf8.strip_initial_bom` or
`Space.trim Space.Ecmascript` explicitly if the protocol requires it.

## Run the examples on both targets

From the repository root, run `opam install . --deps-only`. Save the two
OCaml blocks below, in order, in `demo/main.ml` (create `demo/` first).
The examples use fixed inputs and stop on errors. For external input,
propagate or handle `Error` instead.

### Convert an editor position to a byte offset

The input is A, U+1F600, e and a combining acute accent. The position
after the emoji is UTF-16 offset 3, not byte offset 3.

```ocaml
open Moji

let text = Result.get_ok (Utf16.of_units [|0x41; 0xD83D; 0xDE00; 0x65; 0x301|])

let () =
  let after_emoji = Result.get_ok (offset_of_int Units 3) in
  let pos = Result.get_ok (convert ~src:Units ~dst:Bytes text after_emoji) in
  Printf.printf "%d bytes, %d units, %d scalars, %d graphemes; byte offset %d\n"
    (length_to_int (measure Bytes text))
    (length_to_int (measure Units text))
    (length_to_int (measure Scalars text))
    (Grapheme.count text) (offset_to_int pos)
```

Offsets are zero-based and spans are half-open. `offset_of_int Units 2` succeeds
as a number, but converting it here returns `Error Inside_scalar` because
it splits the surrogate pair. The end is valid; past it gives `Out_of_bounds`.
The type tracks the unit, **not the source text**. After edits, recompute
positions and rebuild any `Index.create` index used for repeated conversions
or slices.

### Highlight a match in the original text

Search `Case.output`, then project the nonempty hit back to `Case.source`
before slicing. Here the final e in the key occupies one scalar, but the
highlight must include the original accent.

```ocaml
let () =
  let mapped =
    Case.lowercase_mapped text
    |> Case.normalize_mapped Normalize.NFKC
    |> Case.remove_accents_mapped
  in
  let start = Result.get_ok (offset_of_int Scalars 2) in
  let stop = end_offset Scalars (Case.output mapped) in
  let output_span = Result.get_ok (Case.output_span ~start ~stop) in
  let hit = Result.get_ok
      (Case.project_to_source ~mode:Case.Cover Scalars mapped ~output_span) in
  let first, last = Case.source_offsets hit in
  let original = Case.slice_source hit in
  Printf.printf "source [%d, %d): %d UTF-8 bytes\n"
    (offset_to_int first) (offset_to_int last)
    (Bytes.length (Utf8.encode original))
```

An `output_span` cannot be passed to `slice` or `Case.slice_source`.
The projected `source_span` retains the original text, so slicing needs no
second text argument.

`Case.Cover` includes the whole source scalar for a partial expansion.
Use `Case.Exact` to reject such matches with `Inside_expansion`. Projection
preserves the metric and cannot undo changes made before `lowercase_mapped`.
For comparison without highlights, `equal` compares exact scalar sequences;
apply `Normalize.apply Normalize.NFC` to both sides for canonical equivalence.
`Case.fold` does default caseless folding, not normalization or locale tailoring.

Run from the root with Node available:

```sh
mkdir -p demo/web
echo '(executable (name main) (libraries moji))' > demo/dune
cat > demo/web/dune <<'EOF'
(copy_files ../main.ml)
(melange.emit (target js) (alias js) (libraries moji-melange))
EOF
opam exec -- dune exec demo/main.exe
opam exec -- dune build @demo/web/js
node _build/default/demo/web/js/demo/web/main.js
```

Each target prints:

```text
8 bytes, 5 units, 4 scalars, 3 graphemes; byte offset 5
source [2, 4): 3 UTF-8 bytes
```

## Avoid boundary bugs

- **Chunked UTF-8:** Create one `Utf8.Decoder` state per stream with
  `Utf8.Decoder.create ()`. Call `feed` sequentially, consume each successful
  result, then check `finish` for a truncated final scalar. A failed call
  returns no partial text. Failure or finish closes the state. Malformed
  input takes precedence over cumulative byte overflow (`max_int`).
  `Invalid_utf8` uses an absolute byte offset; `Invalid_utf8_in_chunk` uses
  a chunk-relative offset only when the absolute position cannot fit.
- **Cursor movement:** Choose the step once with `Cursor.start Bytes text`
  (UTF-8 byte), `Cursor.start Units text` (UTF-16 code unit),
  `Cursor.start Scalars text` or `Cursor.start (Graphemes Units) text`. Keep the
  new cursor from `Cursor.next c` or `Cursor.previous c`; neither changes
  `c`, and each returns `None` at its respective end. For a units cursor,
  `Cursor.unit_at c` reads one unit without moving, high surrogate first.
  Use `Utf16.fold_units` or `Grapheme.iter` for a single pass.
- **Cursor positions:** For 😀, the four steps above take 4, 2, 1 and 1
  moves respectively. The step fixes the coordinate type for both
  `Cursor.at` and `Cursor.position`. With `Cursor.at Units text offset`,
  the offset must be in UTF-16 units. Between surrogates, `Cursor.position c`
  returns `Ok` with unit offset 1. Seeking, slicing or explicitly converting
  that offset with `convert` gives `Error Inside_scalar`, as for an interior
  UTF-8 byte. Grapheme cursors choose a coordinate type once, e.g.
  `Cursor.at (Graphemes Units) text offset` accepts a UTF-16 scalar boundary
  even inside a cluster and keeps reporting UTF-16 offsets.
- **Display limits:** `truncate` with byte, unit or scalar limits alone can
  separate a base from its accent. Use `length_of_int Bytes n` to check a byte
  budget, then call `truncate ~preserve_graphemes:true ~max_bytes text`
  with the checked length. Grapheme and column limits always preserve whole
  clusters, even with a tighter byte budget. Columns estimate terminal width,
  not pixels.

Both targets include the [shared contract](shared/moji_intf.mli) for signatures,
error precedence and capacity limits. [Native](native/moji.mli) extends `Utf8`
with OCaml string adapters; [Melange](melange/moji.mli) extends `Utf16` with
JavaScript string adapters.

## Verify the package

Use OCaml 5.5, Melange 7, Node 24, Python 3, curl and shasum.

```sh
opam install . --deps-only
opam exec -- test/check.sh
python3 test/benchmark.py
```

The first run downloads the Unicode 17 conformance files to `_build/ucd`
and verifies the pinned checksums. Library builds do not need those files.
To regenerate the checked-in tables from the pinned UCD archive, run
`python3 tools/generate.py`. The Unicode data license is in [LICENSE-UNICODE](LICENSE-UNICODE).
The checks compile positive and negative clients, run the shared suite on
Native and Node, and compare output under different locales. The stream
capacity tests seed the internal byte counter near `max_int` rather than
allocating an enormous input.

The [checklist](TEST-CASES.md) defines the expected outcomes. The benchmark
runs five trials per target and writes `_build/bench.csv`. Elapsed times
include the work needed to consume the results. Streaming measurements
include re-encoding each chunk to verify the output. Peak RSS covers the
whole benchmark process. Retained bytes are heap deltas after collection.
Native allocation estimates use GC counters. Node estimates use V8 GC
deltas from a separate traced run. Do not compare GC counters across runtimes
as if they measured the same allocator.
