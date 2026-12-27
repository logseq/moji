include Base
include Transform

module Utf8 = struct
  include Codecs.Utf8

  let of_string s =
    let rec loop i =
      if i = String.length s then Ok s
      else
        let d = String.get_utf_8_uchar s i in
        if Uchar.utf_decode_is_valid d then loop (i + Uchar.utf_decode_length d)
        else Error (Invalid_utf8 i)
    in
    loop 0

  let of_string_lossy s =
    match of_string s with
    | Ok text -> text
    | Error _ -> decode_lossy (Bytes.unsafe_of_string s)

  let to_string (text : t) = text
end

module Utf16 = Codecs.Utf16
