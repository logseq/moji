include Base
include Transform

module Utf8 = Codecs.Utf8

module Utf16 = struct
  include Codecs.Utf16

  let of_js_string s =
    let rec loop i =
      if i = Storage.length s then Ok s
      else
        let cp = Storage.get s i in
        if high cp || low cp then Error (Invalid_utf16 i)
        else loop (i + width Units cp)
    in
    loop 0

  let of_js_string_lossy s =
    match of_js_string s with
    | Ok text -> text
    | Error _ ->
        let b = Storage.create () in
        iter_cp (fun cp -> Storage.add b (if high cp || low cp then 0xfffd else cp)) s;
        Storage.contents b

  let to_js_string (text : t) = text
end
