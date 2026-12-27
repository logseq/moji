# Moji

Moji is an OCaml library for immutable Unicode 17.0.0 text. Native and Melange
share the same scalar representation, codecs and Unicode tables. Only the
runtime string adapters differ.

## Use Moji

Install the local package with `opam install .`. Link `moji` on Native or
`moji.melange` in a Melange library. Both expose the module `Moji`.

| Boundary | Read | Write |
|---|---|---|
| UTF-8 bytes on either target | `Utf8.decode` | `Utf8.encode` |
| UTF-16 units on either target | `Utf16.of_units` | `Utf16.to_units` |
| Native OCaml string | `Utf8.of_string` | `Utf8.to_string` |
| Melange JavaScript string | `Utf16.of_js_string` | `Utf16.to_js_string` |

Use strict decoding to detect malformed input. Choose the `_lossy` variant
only when replacement is intentional. A JS string containing packed bytes
must be unpacked according to its protocol before you call `Utf8.decode`.

```ocaml
open Moji

let counts payload =
  Result.map (fun text ->
      (length_to_int (measure Bytes text),
       length_to_int (measure Units text),
       length_to_int (measure Scalars text),
       Grapheme.count text))
    (Utf8.decode payload)
```

For `A😀e` followed by U+0301, the result is `Ok (8, 5, 4, 3)`. Spans are
half-open. Offsets track the unit, not the identity of the source text.
Use `Index.create` for repeated lookups. For a bidirectional walk, keep
the cursor from `Grapheme.start text` or a successful `Grapheme.at Units text offset`.
Each move shares the boundary index and leaves the old cursor unchanged.
Read a position with `Grapheme.position Bytes cursor` or another metric.
Use `Grapheme.iter` or `Grapheme.count` for one pass without the index.

Combine `truncate` limits for bytes, UTF-16 units, scalars, graphemes and
terminal columns. Use `grapheme_length` and `column_length` for the last two.
Either one keeps whole clusters even when another limit is tighter. Column
width is an estimate, not a measurement of rendered text.

For highlights, search the output
of `Case.lowercase_mapped` and use `Case.project ~mode:Case.Cover metric mapped hit` to
recover the original range in the same metric. Use `Case.Exact` to reject partial expansions.

Keep the mapping through every search transform. For example:

```ocaml
let search_key text =
  Moji.Case.lowercase_mapped text
  |> Moji.Case.normalize_mapped Moji.Normalize.NFKC
  |> Moji.Case.remove_accents_mapped
```

Search `Case.output` of this mapping, not the original text. For an E
followed by U+0301 and x, the key is `ex`. The x projects to the third
source scalar. The e projects to the E and its accent together.

See the [Native](native/moji.mli) and [Melange](melange/moji.mli) contracts
for error precedence and capacity limits.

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
