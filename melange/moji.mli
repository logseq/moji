(** Moji: immutable, well-formed Unicode text.

    Native and Melange use Unicode 17.0.0. Operations preserve scalar sequences
    unless a transformation is explicitly requested. In particular, decoding
    does not normalize, change case, strip a BOM, trim or convert line endings.
    Mutable inputs and outputs must not alias the immutable contents.

    If a required count cannot fit in an [int] or the output exceeds a runtime
    container limit, return [Error Overflow] for fallible operations and raise
    [Invalid_argument] otherwise. This does not cover memory exhaustion. *)

val unicode_version : string
(** The version governing the semantics, ["17.0.0"], not the host version. *)

type t
(** A well-formed JavaScript string. Valid host input is reused, and exporting
    to the same host returns that string directly without transcoding. *)

type utf8
type utf16
type scalar

type _ metric =
  | Bytes : utf8 metric
  | Units : utf16 metric
  | Scalars : scalar metric

type 'u offset
type 'u length
type 'u span = private { start : 'u offset; stop : 'u offset }

type error =
  | Negative of int
  | Overflow
  | Invalid_utf8 of utf8 offset
  | Invalid_utf8_in_chunk of utf8 offset
  | Invalid_utf16 of utf16 offset
  | Invalid_unit of { at : utf16 offset; value : int }
  | Empty_match
  | Reversed
  | Out_of_bounds
  | Inside_scalar
  | Inside_expansion
  | Decoder_closed

(** {1 Coordinates}

    [Bytes] counts UTF-8 bytes, [Units] counts UTF-16 code units and [Scalars]
    counts Unicode scalar values. Offsets are zero-based. Spans include [start]
    and exclude [stop]. The type tracks units, not the identity of a text.

    Numeric constructors check signs and ordering only. Operations on text
    first reject any endpoint past the end with [Out_of_bounds], then any
    endpoint within a scalar with [Inside_scalar]. The end itself is valid.
    These checks also apply to identity conversions, empty spans and indexes. *)

val offset_of_int : 'u metric -> int -> ('u offset, error) result
val length_of_int : 'u metric -> int -> ('u length, error) result
(** Both numeric constructors return [Negative n] for a negative input [n]. *)

val offset_to_int : 'u offset -> int
val length_to_int : 'u length -> int

val advance : 'u offset -> 'u length -> ('u offset, error) result
(** Add a length without consulting a text. Return [Overflow] above [max_int]. *)

val distance : start:'u offset -> stop:'u offset -> ('u length, error) result
val span : start:'u offset -> stop:'u offset -> ('u span, error) result
(** Both accept equal endpoints and report [Reversed] when [start > stop]. *)

val measure : 'u metric -> t -> 'u length
val end_offset : 'u metric -> t -> 'u offset

(** {1 Text}

    Strict decoders report the start of the first malformed sequence. Lossy
    decoders emit one U+FFFD per maximal subpart of an ill-formed sequence,
    without consuming subsequent valid input. Iteration follows logical order. *)

val of_scalar : Uchar.t -> t
val iter : (Uchar.t -> unit) -> t -> unit
val append : t -> t -> t
val equal : t -> t -> bool
(** Compare scalar sequences exactly, without normalization. *)

module Utf8 : sig
  val decode : bytes -> (t, error) result
  val decode_lossy : bytes -> t
  val encode : t -> bytes
  (** Encode as UTF-8 without inserting or removing a BOM. *)

  val strip_initial_bom : t -> t
  (** Remove exactly one leading U+FEFF if present. *)

  module Decoder : sig
    type state
    val create : unit -> state

    val feed : state -> bytes -> (t, error) result
    (** Use one state sequentially. Emit every newly completed scalar, keeping
        at most three bytes of a potentially valid suffix. Empty chunks are valid.
        On an open state, malformed UTF-8 takes precedence over [Overflow].
        Report [Invalid_utf8] at the absolute byte offset of the first malformed
        sequence start, even across chunks. Only if that offset exceeds [max_int],
        report [Invalid_utf8_in_chunk] at its zero-based offset in this chunk.

        If no malformed sequence is detectable, return [Overflow] when the
        cumulative byte count would exceed [max_int]. A potentially valid
        incomplete suffix is not malformed yet. A failed call yields no
        partial text; previously returned text remains valid. *)

    val finish : state -> (unit, error) result
    (** An incomplete suffix gives [Invalid_utf8] at its absolute start.
        Finishing or any failure closes the state. Subsequent calls to either
        operation return [Decoder_closed] before checking any input. *)
  end
end

module Utf16 : sig
  (** Melange only: interpret a JavaScript string as text, not packed bytes. *)
  val of_js_string : string -> (t, error) result
  (** Validate surrogate pairs; [Invalid_utf16] uses a code-unit offset.
      For a binary string, recover the original bytes according to the source
      protocol and call [Utf8.decode] instead. No encoding detection is possible. *)

  val of_js_string_lossy : string -> t
  (** Replace each unpaired surrogate with U+FFFD. *)

  val to_js_string : t -> string
  (** Return JS text preserving U+FEFF, not serialized UTF-16 bytes. *)

  val of_units : int array -> (t, error) result
  (** Read from left to right. Report [Invalid_unit] for integers outside
      0..65535 and [Invalid_utf16] for unpaired surrogates. The earliest
      offending position wins, even for a high surrogate before an invalid integer. *)

  val of_units_lossy : int array -> t
  (** Replace each out-of-range integer or unpaired surrogate with one U+FFFD.
      Do not truncate integers to 16 bits. *)

  val to_units : t -> int array

  val scalar : first:int -> second:int option -> (Uchar.t, error) result
  (** Decode exactly one scalar, not a lookahead. Use the error rules of
      [of_units] with positions relative to this input. After a non-surrogate
      BMP value, an extra unit gives [Invalid_utf16] at 1, or [Invalid_unit]
      at 1 if the extra integer is out of range. *)

  val fold_units : ('a -> int -> 'a) -> 'a -> t -> 'a
  (** Visit UTF-16 units from left to right in constant auxiliary space,
      high surrogate first. Empty text returns the initial accumulator.
      For side effects, use [fold_units (fun () u -> visit u) () text]. *)
end

(** {1 Slicing, conversion and indexing} *)

val slice : 'u metric -> t -> 'u span -> (t, error) result
val convert :
  src:'a metric -> dst:'b metric -> t -> 'a offset -> ('b offset, error) result

type grapheme
type column

val grapheme_length : int -> (grapheme length, error) result
val column_length : int -> (column length, error) result
(** Both constructors reject negative counts with [Error (Negative n)]. *)

val truncate :
  ?preserve_graphemes:bool ->
  ?max_bytes:utf8 length -> ?max_units:utf16 length -> ?max_scalars:scalar length ->
  ?max_graphemes:grapheme length -> ?max_columns:column length -> t -> t
(** Return the longest prefix that fits every limit, or the input without limits.
    Byte, unit and scalar limits alone can split a grapheme but never a scalar.
    Set [preserve_graphemes] to true to keep whole extended graphemes.
    It defaults to false. Grapheme and column limits always keep whole
    graphemes, even when the flag is false.

    Columns estimate terminal width without interpreting tabs or escape sequences.
    Each cluster costs the maximum width of its scalars. Marks, controls, format
    characters and line and paragraph separators cost zero. East Asian wide
    and fullwidth characters, default emoji and standardized emoji presentation
    sequences with U+FE0F cost two. Other scalars cost one. *)

module Index : sig
  type index
  val create : t -> index
  val text : index -> t

  val convert :
    src:'a metric -> dst:'b metric -> index -> 'a offset ->
    ('b offset, error) result

  val slice : 'u metric -> index -> 'u span -> (t, error) result
  (** The index retains its original text. Both operations must return the
      same values and errors as their unindexed counterparts. *)
end

module Normalize : sig
  type form = NFC | NFD | NFKC | NFKD
  val apply : form -> t -> t
  (** Normalize the whole input according to UAX #15. *)
end

module Case : sig
  val lowercase : t -> t
  val uppercase : t -> t
  (** Use full Unicode default case mappings, including contextual rules,
      without locale-specific tailoring. *)

  val fold : t -> t
  (** Full default case folding (C and F, not T or S), without normalization. *)

  type mapped
  val lowercase_mapped : t -> mapped
  val normalize_mapped : Normalize.form -> mapped -> mapped
  (** Normalize the current output and retain its original source ranges. *)

  val remove_accents_mapped : mapped -> mapped
  (** Canonically decompose, discard scalars with nonzero canonical combining
      class, then recompose. Removed marks extend the preceding starter's
      source range. Leading marks have no starter and are dropped. *)

  val source : mapped -> t
  val output : mapped -> t
  (** [source] returns the original input. [output] returns the current transformed text. *)

  type projection = Cover | Exact

  type 'u output_span
  type 'u source_span

  val output_span :
    start:'u offset -> stop:'u offset -> ('u output_span, error) result
  (** Build a search hit in output coordinates. Reject reversed endpoints.
      The caller must use offsets from the same mapped output. *)

  val project_to_source :
    mode:projection -> 'u metric -> mapped -> output_span:'u output_span ->
    ('u source_span, error) result
  (** Map a nonempty span in [output] to the smallest span in [source]
      covering all contributing scalars, in the same metric.
      [Cover] includes the whole source
      scalar even for a partial match of its expansion. [Exact] instead
      returns [Inside_expansion] if the source range overlaps any
      output outside the match, including after canonical reordering.
      For example, matching only the i in the lowercase expansion of U+0130
      covers U+0130 in [Cover] mode and fails in [Exact] mode.

      Check bounds, then scalar boundaries, then reject empty spans with
      [Empty_match] before checking expansion boundaries. Neither mode
      undoes transformations performed before [lowercase_mapped]. *)

  val source_offsets : 'u source_span -> 'u offset * 'u offset
  (** Return the inclusive start and exclusive stop for highlighting. *)

  val slice_source : 'u source_span -> t
  (** Slice the original text retained by the projected span. *)
end

module Space : sig
  type policy = Ecmascript | Unicode_white_space
  val is_space : policy -> Uchar.t -> bool
  (** Use the union of ECMAScript WhiteSpace and LineTerminator, or the
      Unicode White_Space property, respectively. *)

  val trim : ?side:[ `Left | `Right | `Both ] -> policy -> t -> t
  (** Remove matching runs at the chosen ends only. Defaults to both ends. *)

  val is_blank : policy -> t -> bool
  (** True for empty text or when every scalar matches the policy. *)
end

module Grapheme : sig
  (** Default extended grapheme clusters per UAX #29, without tailoring. *)
  val iter : 'u metric -> ('u span -> unit) -> t -> unit
  (** Visit every nonempty cluster span in text order. *)

  val count : t -> int
  (** Count clusters without building a cursor. *)
end

module Cursor : sig
  type (_, _) step =
    | Bytes : (utf8, utf8) step
    | Units : (utf16, utf16) step
    | Scalars : (scalar, scalar) step
    | Graphemes : 'u metric -> (grapheme, 'u) step

  type ('step, 'coord) cursor
  (** Immutable position bound to one text, step and coordinate type. Grapheme cursors build
      and share a linear-size boundary index. Other cursors start in constant
      time and space. Movement and lookup take constant time. *)

  val start : ('s, 'u) step -> t -> ('s, 'u) cursor
  val at : ('s, 'u) step -> t -> 'u offset -> (('s, 'u) cursor, error) result
  (** Start at zero or seek to a checked scalar boundary in linear time.
      A grapheme cursor can start inside a cluster. *)

  val next : ('s, 'u) cursor -> ('s, 'u) cursor option
  val previous : ('s, 'u) cursor -> ('s, 'u) cursor option
  (** Return a new cursor one step away, or [None] at the corresponding end.
      Grapheme steps go to the nearest strictly later or earlier boundary. *)

  val position : ('s, 'u) cursor -> ('u offset, error) result
  (** Read the offset in the coordinate type fixed at creation. Use [convert]
      explicitly for another metric. Inside a scalar, [convert], [slice] and
      [at] reject the offset with [Error Inside_scalar]. *)

  val unit_at : (utf16, utf16) cursor -> int option
  (** Read the current UTF-16 code unit without moving, or [None] at end. *)
end
