open Moji

let hex s = int_of_string ("0x" ^ s)
let fields sep s = List.map String.trim (String.split_on_char sep s)
let words s = List.filter ((<>) "") (fields ' ' s)
let scalar cp = of_scalar (Uchar.of_int cp)
let text = function
  | [] -> invalid_arg "empty sequence"
  | cp :: rest -> List.fold_left (fun t x -> append t (scalar x)) (scalar cp) rest

let sequence s = text (List.map hex (words s))

let records read_lines path expected visit =
  let count = ref 0 and line = ref 0 in
  read_lines path (fun raw ->
    incr line;
    let data = String.trim (List.hd (String.split_on_char '#' raw)) in
    if data <> "" && data.[0] <> '@' then begin
      incr count;
      try visit data with exn ->
        failwith (Printf.sprintf "%s:%d: %s" path !line (Printexc.to_string exn))
    end);
  if !count <> expected then
    failwith (Printf.sprintf "%s: expected %d records, read %d" path expected !count)

let normalization read_lines =
  let open Normalize in
  let listed = Array.make 0x110000 false in
  records read_lines "NormalizationTest.txt" 20034 (fun row ->
    match fields ';' row with
    | [source; c; d; kc; kd; ""] ->
        (match words source with [cp] -> listed.(hex cp) <- true | _ -> ());
        let c = sequence c and d = sequence d in
        let kc = sequence kc and kd = sequence kd in
        let verify input canonical decomposed =
          let expect name form expected =
            if not (equal (apply form input) expected) then failwith name
          in
          expect "NFC" NFC canonical;
          expect "NFD" NFD decomposed;
          expect "NFKC" NFKC kc;
          expect "NFKD" NFKD kd
        in
        List.iter (fun t -> verify t c d) [sequence source; c; d];
        List.iter (fun t -> verify t kc kd) [kc; kd]
    | _ -> failwith "normalization columns");
  for cp = 0 to 0x10ffff do
    if Uchar.is_valid cp && not listed.(cp) then
      let t = scalar cp in
      List.iter (fun form ->
        if not (equal (apply form t) t) then
          failwith (Printf.sprintf "normalization changed U+%04X" cp))
        [NFC; NFD; NFKC; NFKD]
  done

let casing read_lines =
  let lower = Hashtbl.create 1600 and upper = Hashtbl.create 1600 in
  let fold = Hashtbl.create 1600 in
  records read_lines "UnicodeData.txt" 40575 (fun row ->
    let columns = Array.of_list (fields ';' row) in
    let cp = hex columns.(0) in
    if columns.(12) <> "" then Hashtbl.replace upper cp (sequence columns.(12));
    if columns.(13) <> "" then Hashtbl.replace lower cp (sequence columns.(13)));
  records read_lines "SpecialCasing.txt" 119 (fun row ->
    match fields ';' row with
    | [cp; lo; _; up; ""] ->
        Hashtbl.replace lower (hex cp) (sequence lo);
        Hashtbl.replace upper (hex cp) (sequence up)
    | [cp; lo; _; _; "Final_Sigma"; ""] ->
        let input = text [0x41; 0x301; hex cp; 0x301] in
        let expected = text [0x61; 0x301; hex lo; 0x301] in
        if not (equal (Case.lowercase input) expected) then failwith "Final_Sigma";
        let medial = text [0x41; 0x301; hex cp; 0x301; 0x41] in
        let expected = text [0x61; 0x301; 0x3c3; 0x301; 0x61] in
        if not (equal (Case.lowercase medial) expected) then failwith "medial sigma"
    | [_; _; _; _; condition; ""] ->
        (match words condition with
         | ("tr" | "az" | "lt") :: _ -> ()
         | _ -> failwith condition)
    | _ -> failwith "special casing columns");
  records read_lines "CaseFolding.txt" 1618 (fun row ->
    match fields ';' row with
    | [cp; ("C" | "F"); output; ""] -> Hashtbl.replace fold (hex cp) (sequence output)
    | [_; ("T" | "S"); _; ""] -> ()
    | _ -> failwith "case folding columns");
  for cp = 0 to 0x10ffff do
    if Uchar.is_valid cp then
      let input = scalar cp in
      let verify name table transform =
        let expected = Option.value (Hashtbl.find_opt table cp) ~default:input in
        if not (equal (transform input) expected) then
          failwith (Printf.sprintf "%s U+%04X" name cp)
      in
      verify "lowercase" lower Case.lowercase;
      verify "uppercase" upper Case.uppercase;
      verify "fold" fold Case.fold
  done

let space read_lines =
  let white = Array.make 0x110000 false in
  records read_lines "PropList.txt" 1744 (fun row ->
    match fields ';' row with
    | [range; "White_Space"] ->
        (match fields '.' range with
         | [cp] -> white.(hex cp) <- true
         | [lo; ""; hi] -> for i = hex lo to hex hi do white.(i) <- true done
         | _ -> failwith range)
    | [_; _] -> ()
    | _ -> failwith "property columns");
  for cp = 0 to 0x10ffff do
    if Uchar.is_valid cp then
      let u = Uchar.of_int cp in
      let ecma = cp = 0xfeff || (cp <> 0x85 && white.(cp)) in
      if Space.is_space Unicode_white_space u <> white.(cp)
         || Space.is_space Ecmascript u <> ecma then
        failwith (Printf.sprintf "whitespace U+%04X" cp)
  done

let break_marker = function
  | "\xc3\xb7" | "\xf7" -> true
  | "\xc3\x97" | "\xd7" -> false
  | _ -> failwith "break marker"

let grapheme row =
  let rec parse breaks cps = function
    | [last] ->
        Array.of_list (List.rev (break_marker last :: breaks)), List.rev cps
    | marker :: cp :: rest -> parse (break_marker marker :: breaks) (hex cp :: cps) rest
    | [] -> failwith "missing break marker"
  in
  let breaks, cps = parse [] [] (words row) in
  let input = text cps and chars = Array.of_list (List.map Uchar.of_int cps) in
  let n = Array.length chars in
  let verify metric width =
    let pos = ref 0 in
    let points = Array.init (n+1) (fun i ->
      if i > 0 then pos := !pos + width chars.(i-1);
      Result.get_ok (offset_of_int metric !pos)) in
    let expected = ref [] and start = ref points.(0) in
    for i = 1 to n do
      if breaks.(i) then begin
        expected := (!start, points.(i)) :: !expected;
        start := points.(i)
      end
    done;
    let actual = ref [] in
    Grapheme.iter metric (fun s -> actual := (s.start, s.stop) :: !actual) input;
    if !actual <> !expected then failwith "grapheme spans";
    let rec nearest step i =
      if i < 0 || i > n then None
      else if breaks.(i) then Some points.(i)
      else nearest step (i+step)
    in
    Array.iteri (fun i point ->
      let cursor = Result.get_ok (Cursor.at Graphemes metric input point) in
      let step move = Option.map (fun c -> Result.get_ok (Cursor.position metric c)) (move cursor) in
      if step Cursor.next <> nearest 1 (i+1) then failwith "next";
      if step Cursor.previous <> nearest (-1) (i-1) then failwith "prev")
      points
  in
  verify Bytes Uchar.utf_8_byte_length;
  verify Units (fun u -> Uchar.utf_16_byte_length u / 2);
  verify Scalars (fun _ -> 1)

let run (read_lines : string -> (string -> unit) -> unit) =
  if unicode_version <> "17.0.0" then failwith "Unicode version";
  normalization read_lines;
  casing read_lines;
  space read_lines;
  records read_lines "auxiliary/GraphemeBreakTest.txt" 766 grapheme;
  print_endline "Unicode 17.0.0 N07 K13 S07 G10 passed"
