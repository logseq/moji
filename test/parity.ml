open Moji

let emit text =
  Utf16.fold_units (fun () u -> Printf.printf "%x," u) () text;
  print_char ';'

let run () =
  let alphabet = [|0; 0x85; 0xfeff; 0x130; 0xdf; 0x3a3; 0x391; 0x301; 0x1100;
                   0x1161; 0x11a8; 0x200d; 0x1f469; 0x1f1e6; 0x1f1e7; 0x10ffff|] in
  let seed = ref 42 in
  let rand () = seed := (!seed * 25173 + 13849) land 65535; !seed in
  for size = 0 to 127 do
    let text = Array.init size (fun _ ->
        let n = rand () in
        if n mod 3 = 0 && Uchar.is_valid n then n else alphabet.(n lsr 12))
      |> Array.map (fun cp -> of_scalar (Uchar.of_int cp))
      |> Array.fold_left append (Result.get_ok (Utf16.of_units [||])) in
    let mapped = Case.lowercase_mapped text in
    List.iter emit [text; Case.output mapped; Case.uppercase text; Case.fold text;
                    Space.trim Ecmascript text; Space.trim Unicode_white_space text];
    List.iter (fun form -> emit (Normalize.apply form text))
      Normalize.[NFC; NFD; NFKC; NFKD];
    Grapheme.iter Units (fun span -> Printf.printf "%d," (offset_to_int span.stop)) text;
    print_newline ()
  done
