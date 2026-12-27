open Moji

let check_strings () =
  let module U = Utf16 in
  List.iter (fun input ->
      let text = Result.get_ok (U.of_js_string input) in
      assert (Obj.repr text == Obj.repr input);
      assert (Obj.repr (U.of_js_string_lossy input) == Obj.repr input);
      assert (U.to_js_string text == input);
      assert (equal text (U.of_js_string_lossy input)))
    [""; "\000\r\n"; Js.String.fromCharCodeMany [|0xfeff; 101; 0x301; 0xfeff|];
     {js|中😀|js}; String.make 10000 'a'];
  let bad = Js.String.fromCharCodeMany [|65; 0xd800; 66|] in
  assert (U.of_js_string bad = Error (Invalid_utf16 (Result.get_ok (offset_of_int Units 1))));
  assert (U.to_units (U.of_js_string_lossy bad) = [|65; 0xfffd; 66|]);
  assert (U.to_units (Result.get_ok (U.of_js_string {js|中😀|js})) =
          [|0x4e2d; 0xd83d; 0xde00|]);
  let packed = Js.String.fromCharCodeMany [|0xe4; 0xb8; 0xad|] in
  let bytes = Bytes.init 3 (fun i -> Char.chr [|0xe4; 0xb8; 0xad|].(i)) in
  let raw = Result.get_ok (U.of_js_string packed) in
  let decoded = Result.get_ok (Utf8.decode bytes) in
  assert (length_to_int (measure Scalars raw) = 3);
  assert (U.to_js_string decoded = {js|中|js})

let read_lines file f =
  Node.Fs.readFileAsUtf8Sync ("_build/ucd/" ^ file)
  |> Js.String.split ~sep:"\n" |> Array.iter f

external clock : unit -> float = "now" [@@mel.scope "performance"]
let now () = clock () /. 1000.
external collect : unit -> unit = "gc"
external memory : unit -> < heapUsed : float > Js.t = "memoryUsage" [@@mel.scope "process"]
let heap () = (memory ())##heapUsed
let allocated () = nan
