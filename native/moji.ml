include Base
include Transform

module Utf8 = struct
  include Codecs.Utf8

  let of_string s = decode (Bytes.of_string s)
  let of_string_lossy s = decode_lossy (Bytes.of_string s)
  let to_string text = Bytes.to_string (encode text)
end

module Utf16 = Codecs.Utf16
