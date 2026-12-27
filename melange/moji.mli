include Moji_intf.S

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

  include module type of Utf16
end
