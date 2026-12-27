open Moji

let check_strings () =
  let module U = Utf8 in
  List.iter (fun input ->
      let text = Result.get_ok (U.of_string input) in
      assert (Obj.repr text == Obj.repr input);
      assert (Obj.repr (U.of_string_lossy input) == Obj.repr input);
      assert (U.to_string text == input);
      assert (equal text (U.of_string_lossy input));
      assert (equal text (Result.get_ok (U.decode (Bytes.of_string input)))))
    [""; "\000\r\n"; "\u{feff}e\u{301}\u{feff}"; "中😀"];
  let bad = "A\xffB" in
  assert (U.of_string bad = Error (Invalid_utf8 (Result.get_ok (offset_of_int Bytes 1))));
  assert (U.to_string (U.of_string_lossy bad) = "A\u{fffd}B")

let read_lines file f =
  In_channel.with_open_bin ("_build/ucd/" ^ file) (fun ic ->
      let rec loop () =
        match input_line ic with
        | line -> f line; loop ()
        | exception End_of_file -> ()
      in
      loop ())

let now = Unix.gettimeofday
let collect = Gc.full_major
let allocated = Gc.allocated_bytes
let heap () =
  let stat = Gc.stat () in
  float_of_int stat.live_words *. float_of_int (Sys.word_size / 8)
