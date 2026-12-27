include Moji_intf.S

module Utf8 : sig
  (** Native only: interpret an OCaml string as UTF-8 text. *)
  val of_string : string -> (t, error) result
  (** Validate UTF-8 without guessing the encoding. Report [Invalid_utf8] at a byte offset. *)

  val of_string_lossy : string -> t
  (** Use the same replacement rules as [decode_lossy]. *)

  val to_string : t -> string
  (** Return UTF-8, keeping an initial U+FEFF without adding a BOM. *)

  include module type of Utf8
end
