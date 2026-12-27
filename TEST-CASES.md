# Moji acceptance checklist

These 166 groups define the acceptance criteria. See [verification](README.md#verify-the-package). Cover every listed
variant on Native and Melange unless target-specific. Use the shared vectors
for encoding, measuring, conversion, segmentation and indexing.

- B, U, S and G count UTF-8 bytes, UTF-16 code units, Unicode scalars and extended grapheme clusters. G is a cluster count, not a coordinate metric.
- Offsets are zero-based; spans exclude the end. @ marks the error position. Success omits Ok.
- Byte and code point sequences use hexadecimal. Positions and counts are decimal. � denotes U+FFFD. Slashes between byte sequences separate chunks.
- Use all applicable records from the [Unicode 17.0.0 data files](https://www.unicode.org/Public/17.0.0/ucd/). For benchmarks record the platform, runtime, input size and repetitions.

## T Static types and encapsulation

| ID | Operation | Input or condition | Expected outcome |
|---|---|---|---|
| T01 | Abstract values | Use a string as text or an int as an offset or length | Reject all |
| T02 | Private span | Construct or update a record externally; read start and stop | Reject writes; allow reads |
| T03 | span, distance | Start in Bytes and stop in Units | Reject |
| T04 | advance | Two offsets, reversed argument roles or mixed units | Reject |
| T05 | slice, Index.slice | Byte span with Units; scalar span with Bytes | Reject |
| T06 | convert, Index.convert | Wrong source unit or use result in a unit other than dst | Reject |
| T07 | truncate | Pass a unit length or byte offset as max_bytes, a byte length as max_units, or mix up scalar, grapheme and column lengths | Reject |
| T08 | Case.project_to_source, slice_source | Mix output, source and ordinary spans; span or result metric mismatched in either mode; omit ~mode in a fully applied call expecting a result | Reject; a span from another text is not statically distinguishable |
| T09 | Cursor.at, position, next, previous, unit_at; Grapheme.iter | Mismatch seek or position with cursor coordinates or callback span with selected metric; change step or coordinate type during movement, read a unit from a byte cursor or move an offset | Reject |
| T10 | Opaque state | Forge or interchange index, mapped, cursor and Decoder.state | Reject |
| T11 | Inference | Use each metric with measure, end_offset and as convert destination | Infer length, offset and offset in that metric |
| T12 | Top-level conversions | Refer to of_string, of_string_lossy, to_string or their JS equivalents directly under Moji | Reject on both targets |
| T13 | Platform boundaries | Use the three Utf16 JS conversions on Native or the three Utf8 string conversions on Melange | Reject |
| T14 | Encoded inputs | Pass a string to Utf8.decode, decode_lossy, Utf16.of_units or of_units_lossy | Reject; require bytes or int array respectively |

## C Coordinates and text

| ID | Operation | Input or condition | Expected outcome |
|---|---|---|---|
| C01 | unicode_version | Both targets under different locales | 17.0.0 |
| C02 | offset_of_int, length_of_int | Each metric with -1 and min_int | Negative carrying the input |
| C03 | offset_to_int, length_to_int | Construct and read 0, 1, max_int in each metric | Same number, no text validation |
| C04 | advance | 0+0, 3+4, max_int+0, max_int+1 | 0, 7, max_int, Overflow |
| C05 | distance, span | 2 to 5, 2 to 2, 5 to 2 | Lengths 3, 0, Reversed; spans [2,5), [2,2), Reversed |
| C06 | distance, advance | Every ordered pair including 0 to max_int | Advancing by the distance recovers the end |
| C07 | Native Utf8.of_string/to_string; Melange Utf16.of_js_string/to_js_string | Empty, NUL, CRLF, leading and internal FEFF, decomposed accents | Store the host string itself and return it directly, preserving line endings and BOM |
| C08 | Utf8.of_string, of_string_lossy | Native: 41 FF 42 | Invalid_utf8@1; lossy A�B |
| C09 | Utf16.of_js_string, of_js_string_lossy | Melange: 0041 D800 0042 | Invalid_utf16@1; lossy A�B |
| C10 | Utf8.of_string_lossy or Utf16.of_js_string_lossy | All well-formed runtime strings on the corresponding target | Reuse the original host string as in strict decoding |
| C11 | of_scalar, iter | 0000, 007F, 0080, 07FF, 0800, D7FF, E000, FFFF, 10000, 10FFFF | One visit with the original value, including noncharacters |
| C12 | iter | Empty; A中😀 | No visits; 0041, 4E2D, 1F600 in order |
| C13 | append | Empty on either side; e then 0301; A then FEFF B | Identity; two scalars; internal BOM retained |
| C14 | equal | Same text from different inputs; é vs e + 0301; A vs a | True, false, false |
| C15 | append, equal | Three arbitrary texts grouped either way | Equal results; inputs unchanged |
| C16 | Utf8.of_string, to_string | Native: E4 B8 AD F0 9F 98 80 | 中😀, same seven bytes as Utf8.decode/encode round trip |
| C17 | Utf16.of_js_string, to_js_string | Melange: 中😀 | 4E2D D83D DE00, preserved as with Utf16.of_units/to_units |
| C18 | JS text vs bytes | Melange: 00E4 00B8 00AD via Utf16.of_js_string vs E4 B8 AD via Utf8.decode | Three original scalars vs one 中; no implicit reinterpretation |

## V Shared vectors

| ID | Operation | Input or condition | B / U / S / G |
|---|---|---|---|
| V01 | Empty | Empty | 0 / 0 / 0 / 0 |
| V02 | ASCII | ABC | 3 / 3 / 3 / 3 |
| V03 | CJK | 中文 | 6 / 2 / 2 / 2 |
| V04 | Supplementary | 😀 | 4 / 2 / 1 / 1 |
| V05 | Decomposed | e + 0301 | 3 / 2 / 2 / 1 |
| V06 | Flag | 🇨🇳 | 8 / 4 / 2 / 1 |
| V07 | Family | 👨‍👩‍👧‍👦 | 25 / 11 / 7 / 1 |
| V08 | Mixed | A😀e + 0301 | 8 / 5 / 4 / 3 |
| V09 | Byte reinterpretation | Â£中 | 7 / 3 / 3 / 3; retain 00C2 and 00A3 |
| V10 | Coordinate conversion | 中😀Hello | 12 / 8 / 7 / 7; byte 7 is unit 3 |
| V11 | Expansion | İİx | 5 / 3 / 3 / 3 |
| V12 | Greek | ΟΣ; ΟΣΑ | 4 / 2 / 2 / 2; 6 / 3 / 3 / 3 |
| V13 | German | ß | 2 / 1 / 1 / 1 |
| V14 | Truncation | A😀BC | 7 / 5 / 4 / 4 |
| V15 | BOM | FEFF + title | 8 / 6 / 6 / 6 |
| V16 | NUL | 0000 | 1 / 1 / 1 / 1 |
| V17 | Line ending | 000D 000A | 2 / 2 / 2 / 1 |

## U UTF-8

| ID | Operation | Input or condition | Expected outcome |
|---|---|---|---|
| U01 | encode, decode | All V vectors | Exact round trip and byte counts |
| U02 | encode, decode | A中😀 | 41 E4 B8 AD F0 9F 98 80 in both directions |
| U03 | Width boundaries | 007F; 0080; 07FF; 0800 | 7F; C2 80; DF BF; E0 A0 80 |
| U04 | Valid extremes | D7FF; E000; FFFF; 10000; 10FFFF | ED 9F BF; EE 80 80; EF BF BF; F0 90 80 80; F4 8F BF BF |
| U05 | decode, decode_lossy | 80; BF; FF; FE | Invalid_utf8@0; one � each |
| U06 | Overlong encodings | C0 AF; E0 80 AF; F0 80 80 AF | Invalid_utf8@0; 2, 3, 4 replacements respectively |
| U07 | Surrogates | ED A0 80; ED BF BF | Invalid_utf8@0; three replacements each |
| U08 | Out of range | F4 90 80 80; F5 80 80 80 | Invalid_utf8@0; four replacements each |
| U09 | Incomplete suffix | C2; E4 B8; F0 9F 98 | Invalid_utf8@0; one replacement each |
| U10 | Bad continuation | 41 E2 82 42; 41 F0 9F 42 | Invalid_utf8@1; A�B for each |
| U11 | Resynchronization | E2 28 A1; C2 C2 A2; FF 41 FF | Invalid_utf8@0; �(�, �¢, �A� |
| U12 | Absolute byte offset | E4 B8 AD FF 80 | Invalid_utf8@3; 中�� |
| U13 | Literal replacement | EF BF BD | Both decoders return � without error |
| U14 | strip_initial_bom | Empty; A; FEFF; FEFF FEFF A; A FEFF | Empty; A; empty; FEFF A; A FEFF |
| U15 | Ownership | Overwrite decoded input or encoded output | Text and subsequent encodings unchanged |

## D Utf8.Decoder

| ID | Operation | Input or condition | Expected outcome |
|---|---|---|---|
| D01 | create, finish | Finish immediately or after empty chunks | Success; each empty chunk yields empty text |
| D02 | feed | F0 9F / 98 80 | Empty, 😀; finish succeeds |
| D03 | feed | 41 E4 / B8 / AD 42 F0 / 9F 98 / 80 | A, empty, 中B, empty, 😀 |
| D04 | feed | EF / BB / BF 41 / EF BB BF | Empty, empty, FEFF A, FEFF |
| D05 | feed | E4 / empty / B8 AD | Empty, empty, 中 |
| D06 | feed | 41 F0 9F / 41 | A, Invalid_utf8@1 |
| D07 | feed, finish | 41 F0 9F then finish | A, Invalid_utf8@1 at finish |
| D08 | Early rejection | E0 80; ED A0; F4 90; FF | Invalid_utf8@0 during feed, not at finish |
| D09 | Atomic delivery | 41 / 42 FF 43 | A, Invalid_utf8@2; no B delivered |
| D10 | Absolute positions | E4 B8 AD / F0 9F 98 80 / C2 41 | 中, 😀, Invalid_utf8@7 |
| D11 | Closed state | After successful finish, failed feed or failed finish, feed empty or nonempty data and finish again | Decoder_closed for every call |
| D12 | Ownership | Feed F0 9F, overwrite buffer, feed 98 80 | 😀 |
| D13 | Isolation | Interleave separate states for split 中 and 😀 | Independent results and closure |
| D14 | Capacity | After max_int ASCII bytes, separately feed 41 or an incomplete C2 | Overflow in each case; state closes |
| D15 | Chunk invariance | Every partition of short V and U inputs, including one byte at a time and inserted empty chunks | Concatenated success or absolute first error matches whole decoding |
| D16 | Malformed at the limit | After max_int ASCII bytes, feed FF | Invalid_utf8 at max_int, not Overflow; state closes |
| D17 | Split malformed sequence | After max_int - 1 ASCII bytes, feed C2 then 41 in separate chunks | First call buffers C2; second reports Invalid_utf8 at max_int - 1 and closes |
| D18 | Unrepresentable absolute position | After max_int ASCII bytes, feed 41 FF in one chunk | Invalid_utf8_in_chunk at 1, not Overflow; no partial output; state closes |

## W UTF-16

| ID | Operation | Input or condition | Expected outcome |
|---|---|---|---|
| W01 | of_units, to_units | V vectors and supplementary extremes | Exact round trip; 10000 maps to D800 DC00 and 10FFFF to DBFF DFFF |
| W02 | scalar | 0041, D7FF, E000, FFFF without second | Original scalar |
| W03 | scalar | D83D DE00; D800 DC00; DBFF DFFF | 1F600; 10000; 10FFFF |
| W04 | scalar | D800; DC00; DC00 D800; D800 0041; D800 D800 | Invalid_utf16@0 |
| W05 | scalar | 0041 0042; 0041 DC00 | Invalid_utf16@1, no ignored second unit |
| W06 | scalar | First -1; 0041 followed by decimal 65536 | Invalid_unit at 0 and 1 with original value |
| W07 | of_units, of_units_lossy | 0041 D800; 0041 DC00 | Invalid_utf16@1; A� for both |
| W08 | Resynchronization | D800 D83D DE00; DC00 D800; D800 0041 DC00 | Invalid_utf16@0; �😀, ��, �A� |
| W09 | Out-of-range integers | 0041 then each of -1, decimal 65536, max_int, min_int | Invalid_unit at 1 with original value; A� without masking |
| W10 | Mixed failures | D800 then -1; -1 then D800 | Invalid_utf16@0; Invalid_unit at 0; both lossy results �� |
| W11 | Unit offset | D83D DE00 DC00 | Invalid_utf16@2; 😀� |
| W12 | Ownership | Overwrite source or output array | Text and later exports unchanged |
| W13 | fold_units | A😀中; empty | A unit accumulator visits 0041 D83D DE00 4E2D in order; a count starting at 7 yields 11; empty input makes no calls and returns the initial accumulator |
| W14 | Cursor.start Units, unit_at, next | 😀; empty; interleaved cursors | D83D then DE00 then always None; empty always None; independent positions |
| W15 | Traversal equivalence | All V vectors and long strings, pausing and resuming cursors | Fold and cursor agree with to_units without skips or repeats |

## P Slicing, conversion and indexing

| ID | Operation | Input or condition | Expected outcome |
|---|---|---|---|
| P01 | measure, end_offset | All V vectors and metrics | Same numeric values as the first three counts, distinct types |
| P02 | convert | A😀B, all nine directions | Matching boundaries B:0,1,5,6; U:0,1,3,4; S:0,1,2,3 |
| P03 | convert | A😀B at B:2,3,4 or U:2 including identity | Inside_scalar |
| P04 | convert | A😀B at B:7, U:5, S:4 and max_int | Out_of_bounds |
| P05 | slice | A😀B at B:[1,5), U:[1,3), S:[1,2) | 😀 for each |
| P06 | slice | Empty spans at all valid boundaries including end and empty text; full span | Empty; original text |
| P07 | slice | A😀B at U:[2,2), [1,2), [2,3) | Inside_scalar |
| P08 | slice | A😀B at U:[2,5), [4,5) | Out_of_bounds takes priority |
| P09 | slice | e + 0301 at S:[1,2) | Combining mark alone; no grapheme constraint |
| P10 | truncate | A😀BC with byte limits 0 through 8 | Empty, A, A, A, A, A😀, A😀B, A😀BC, A😀BC |
| P11 | truncate | A😀BC with unit limits 0 through 5 | Empty, A, A, A😀, A😀B, A😀BC |
| P12 | truncate | A😀BC with (B,U) limits (5,2), (4,3), (6,3), (0,5) | A, A, A😀, empty |
| P13 | truncate | e + 0301 at one byte; 😀 at one unit; no limits; empty | e; empty; original; empty |
| P14 | truncate | 200 copies of A then 😀; 50 copies of 😀; both limited to (200,160) | 160 copies of A; 50 copies of 😀 |
| P15 | Index.create, Index.text | Empty, ASCII, mixed and repeated content; interleave indexes | Original text for each; independent queries |
| P16 | Index.convert, Index.slice | Repeat all conversion and slicing cases in forward, reverse and random order | Identical results and error precedence to direct operations |
| P17 | truncate | e + 0301, 中, woman technologist, heart + FE0F. Limit by scalar, grapheme or column, alone or with a tighter limit | One scalar keeps e by default. With preserve_graphemes, one byte keeps nothing and five scalars keep only the accented e and 中. One grapheme keeps the accent too. Column limits 4, 6 and 7 retain 2, 3 and 4 whole clusters. Mixed limits never split a cluster when a grapheme or column limit applies. |

## N Normalize

| ID | Operation | Input or condition | Expected outcome |
|---|---|---|---|
| N01 | apply | Empty, ASCII, NUL, FEFF under all forms | Unchanged |
| N02 | NFC, NFKC | e + 0301; 1100 1161 11A8 | é; AC01 |
| N03 | NFD, NFKD | é; AC01 | 0065 0301; 1100 1161 11A8 |
| N04 | Compatibility | FB01, FF21, 2460 | Unchanged under NFC/NFD; fi, A, 1 under NFKC/NFKD |
| N05 | Ordering | NFD of 0061 0315 0300 and 0061 0301 0300 | 0061 0300 0315; equal classes retain order in second input |
| N06 | Across joins | Append separately NFC-normalized e and 0301, then apply NFC | Two scalars before whole-text NFC; é after |
| N07 | Conformance | Every NormalizationTest.txt record | All four forms satisfy the specified five-column relations and are idempotent |

## K Case mapping and projection

Unless marked otherwise, example spans use UTF-16 units. Check projection in all three metrics.

| ID | Operation | Input or condition | Expected outcome |
|---|---|---|---|
| K01 | lowercase, uppercase, fold | Empty, ASCII, CJK, 😀, NUL | Only ASCII letters change as appropriate |
| K02 | lowercase, lowercase_mapped | ΟΣ; ΟΣΑ; Σ; ΟΣ + 0301; ΟΣ + 0301 + Α | ος; οσα; σ; ος + 0301; οσ + 0301 + α |
| K03 | lowercase, uppercase | Lowercase I and İ; uppercase i and ı across locales | i and i + 0307; I and I, independent of locale |
| K04 | uppercase, fold | ß and ﬃ | SS and FFI; ss and ffi |
| K05 | fold | Σ, σ, ς; İ; é vs e + 0301 | All three become σ; i + 0307; final pair remains distinct |
| K06 | source, output | İİx, empty and V vectors | Source unchanged; output equals whole-text lowercase, first output i + 0307 + i + 0307 + x |
| K07 | project_to_source (Cover and Exact) | Output of İİx at [4,5), [0,2), [0,5); slice projected [2,3) from lowercase İxy | Both give [2,3), [0,1), [0,3); slice returns x, not y |
| K08 | project_to_source (Cover and Exact) | Output of İx at [0,1), [1,2), [1,3) | Cover [0,1), [0,1), [0,2); Exact always Inside_expansion |
| K09 | project_to_source (Cover and Exact) | Output of İİx at [1,3) | Cover [0,2); Exact Inside_expansion |
| K10 | project_to_source (Cover and Exact) | Output of İ😀 at [2,4), [2,3), [3,3), [3,5) | [1,3), Inside_scalar, Inside_scalar, Out_of_bounds |
| K11 | project_to_source (Cover and Exact) | Output of İx at [1,1), [3,3); empty at [0,0) | Empty_match before checking expansion boundaries |
| K12 | project_to_source (Cover and Exact) | ASCII, CJK and emoji without length changes | All valid nonempty spans retain coordinates; surrogate pairs are indivisible |
| K13 | Conformance | UnicodeData.txt, SpecialCasing.txt and CaseFolding.txt | Full default mappings including language-independent context; use C/F and exclude T/S for folding |
| K14 | mapped lowercase, NFKC and accent removal | E + 0301 + X + FB03; a + 0327 + 0301 | Recover X and the accented E; Exact rejects partial ligatures and overlapping source ranges |

## S Space

| ID | Operation | Input or condition | Expected outcome |
|---|---|---|---|
| S01 | is_space | 0009–000D, 0020, 00A0, 1680, 2000–200A, 2028, 2029, 202F, 205F, 3000 | Both policies true |
| S02 | is_space, is_blank | FEFF; 0085 | Only Ecmascript; only Unicode_white_space |
| S03 | is_space | 0000, 180E, 200B, 2060, letters, combining marks | Neither policy |
| S04 | trim | A B with surrounding spaces; Left, Right, Both and default | Remove only the selected ends; preserve internal space; default equals Both |
| S05 | trim | FEFF A 0085 | Ecmascript leaves A 0085; Unicode_white_space leaves FEFF A |
| S06 | trim, is_blank | Empty, only whitespace, whitespace enclosing 200B | First two trim to empty and are blank; last retains 200B and is not blank |
| S07 | Property coverage | Every scalar against White_Space in PropList.txt | Unicode policy matches exactly; Ecmascript removes 0085 and adds FEFF |

## G Grapheme and cursor movement

| ID | Operation | Input or condition | Expected outcome |
|---|---|---|---|
| G00 | Cursor.next, previous, position | A😀B by byte, unit and scalar | Visit every offset in both directions; interior seeks give Inside_scalar; original cursor unchanged |
| G01 | count, iter, start, next, previous | Empty at 0 | Zero clusters; no callback; None in both directions |
| G02 | count, iter, position | A👨‍👩‍👧‍👦B | Three clusters; same cursor boundaries B:0,1,26,27; U:0,1,12,13; S:0,1,8,9 |
| G03 | at, next, previous | e + 0301 from S:1 | Next 2, previous 0; input cursor stays at 1 |
| G04 | next, previous | A😀B from U:1 and 3; outward from start or end | (3,0), (4,1); None outward |
| G05 | at | 😀 at B:1,2,3 and U:1; S:2 | Inside_scalar for the first two groups; Out_of_bounds for the last |
| G06 | iter | CR LF; CR A LF; NUL then a combining mark | 1, 3, 2 clusters |
| G07 | iter | Three and four consecutive regional indicators | S:[0,2) [2,3) and [0,2) [2,4) |
| G08 | iter | 👍🏽; ✈️; 1️⃣; 1100 1161 11A8; 0915 094D 0937 | One cluster each |
| G09 | iter | Two leading combining marks followed by A; 0600 followed by A | Two clusters; one cluster |
| G10 | Conformance | Every auxiliary/GraphemeBreakTest.txt record in all three metrics | Exact boundaries; from every scalar boundary next and previous find the nearest strictly later and earlier boundaries |

## R Cross-target properties and performance

| ID | Operation | Input or condition | Expected outcome |
|---|---|---|---|
| R01 | Scalar domain | 0000 through 10FFFF excluding D800–DFFF | of_scalar, iter and both encodings round-trip noncharacters, private-use and unassigned values too |
| R02 | Well-formed text | Arbitrary scalars, long runs, mixed scripts and embedded NUL | Both round trips preserve equal; encoded sizes and scalar visits match measure |
| R03 | Coordinates | Each valid prefix and ordered pair of boundaries | Conversion round trips, equivalent slices and concatenation reconstructing the input |
| R04 | Truncation | Arbitrary text and one or both limits | Scalar prefix satisfies all limits; next scalar would exceed one; idempotent |
| R05 | Streaming | Arbitrary byte streams, random partitions, incomplete suffixes and empty chunks within capacity | Same absolute first error or concatenated output as decode; lossy whole decoding follows maximal subparts |
| R06 | Unit arrays | Arbitrary integers including malformed surrogates and out-of-range values | Strict first error; well-formed lossy output; agreement on valid inputs |
| R07 | Mapping | Lowercase arbitrary text; combine seeded fragments with NFKC expansion, composition, mark reordering and accent removal. Check every nonempty scalar-aligned output span in each metric. | Cover returns the minimal span of all contributors; Exact agrees unless a linear scan finds an outside output overlapping that span |
| R08 | Whitespace and clusters | Both policies, every metric, arbitrary text | Trimming is idempotent; default trim is empty iff blank; clusters partition text; forward and reverse boundary walks agree |
| R09 | Parity | Identical explicit bytes, units and scalars across host versions and locales within shared capacity | Same scalars, errors, offsets, spans and properties; no host-version exclusions |
| R10 | Capacity | Valid input with unrepresentable count or container length, excluding memory exhaustion | Overflow for result APIs, Invalid_argument otherwise; no wrapping |
| R11 | Traversal benchmark | Increasing ASCII, CJK, emoji and mixed data; arrays, folds with unit and numeric accumulators, early and full cursor reads | Same visited units; constant auxiliary live space except materialized arrays; record time, allocations and peak memory |
| R12 | Index benchmark | 10,000 random span queries on long text, direct and indexed | Equal results; separate build, query, copy and memory costs |
| R13 | Case benchmark | Plain text, dense İ and contextual Greek | Same output; report time, allocations and retained mapping size separately |
| R14 | Streaming benchmark | Same large input whole and in single-byte, 4 KiB and irregular chunks | Same output; record throughput and peak space; retain at most three pending bytes, no input history |
