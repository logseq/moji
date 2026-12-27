include Base
include Transform

module Utf8 = Codecs.Utf8

module Utf16 = struct
  include Codecs.Utf16

  let units s =
    Array.init (Js.String.length s) (fun index ->
        int_of_float (Js.String.charCodeAt ~index s))

  let of_js_string s = of_units (units s)
  let of_js_string_lossy s = of_units_lossy (units s)

  let to_js_string text =
    let n = Array.length text in
    let chunk = 4096 in
    try
      if n <= chunk then Js.String.fromCodePointMany text
      else
        Array.init (1 + (n - 1) / chunk) (fun i ->
            let start = i * chunk in
            Js.String.fromCodePointMany (Array.sub text start (min chunk (n - start))))
        |> Js.Array.join ~sep:""
    with Js.Exn.Error _ -> invalid_arg "Moji.Utf16.to_js_string"
end
