open Moji

let check id condition = if not condition then failwith id
let ok id = function Ok x -> x | Error _ -> failwith id
let off m n = ok "offset" (offset_of_int m n)
let len m n = ok "length" (length_of_int m n)
let range m a b = ok "span" (span ~start:(off m a) ~stop:(off m b))
let endpoints s = offset_to_int s.start, offset_to_int s.stop

let bytes octets =
  let b = Bytes.create (Array.length octets) in
  Array.iteri (fun i n -> Bytes.set b i (Char.chr n)) octets;
  b

let empty = ok "empty" (Utf8.decode Bytes.empty)
let scalar n = of_scalar (Uchar.of_int n)
let text xs = Array.fold_left (fun t n -> append t (scalar n)) empty xs

let expect id xs t =
  let i = ref 0 in
  iter (fun u ->
      check id (!i < Array.length xs && Uchar.to_int u = xs.(!i));
      incr i) t;
  check id (!i = Array.length xs)

let expect_result id expected actual =
  match expected, actual with
  | Ok xs, Ok t -> expect id xs t
  | Error e, Error actual -> check id (e = actual)
  | _ -> failwith id

let coordinates m =
  List.iter (fun n ->
      check "C02 offset" (offset_of_int m n = Error (Negative n));
      check "C02 length" (length_of_int m n = Error (Negative n))) [-1; min_int];
  let points = [0; 1; 2; 5; max_int] in
  List.iter (fun a ->
      let start = off m a in
      check "C03" (offset_to_int start = a && length_to_int (len m a) = a);
      List.iter (fun b ->
          let stop = off m b in
          let d = distance ~start ~stop and s = span ~start ~stop in
          if a > b then
            check "C05 reversed" (d = Error Reversed && s = Error Reversed)
          else begin
            let delta = ok "C05 distance" d in
            check "C05" (length_to_int delta = b - a &&
                         endpoints (ok "C05 span" s) = (a, b));
            check "C06" (Result.map offset_to_int (advance start delta) = Ok b)
          end) points) points;
  List.iter (fun (a, b, result) ->
      check "C04" (Result.map offset_to_int (advance (off m a) (len m b)) = result))
    [0, 0, Ok 0; 3, 4, Ok 7; max_int, 0, Ok max_int; max_int, 1, Error Overflow]

let smile = 0x1f600
let family = [|0x1f468; 0x200d; 0x1f469; 0x200d; 0x1f467; 0x200d; 0x1f466|]
let accent = [|0x65; 0x301|]
let expansion = [|0x130; 0x130; 0x78|]
let mixed = [|0x41; smile; 0x42|]
let hello = [|0x4e2d; smile; 0x48; 0x65; 0x6c; 0x6c; 0x6f|]
let title = [|0xfeff; 0x74; 0x69; 0x74; 0x6c; 0x65|]

let () =
  check "C01" (unicode_version = "17.0.0");
  coordinates Bytes;
  coordinates Units;
  coordinates Scalars;
  List.iter (fun n -> expect "C11" [|n|] (scalar n))
    [0; 0x7f; 0x80; 0x7ff; 0x800; 0xd7ff; 0xe000; 0xffff; 0x10000; 0x10ffff];
  expect "C12" [||] empty;
  let xs = [|0x41; 0x4e2d; smile|] in
  let a = text xs and b = scalar 0x65 and c = scalar 0x301 in
  expect "C12" xs a;
  expect "C13" xs (append empty a);
  expect "C13" xs (append a empty);
  expect "C13" accent (append b c);
  expect "C13" [|0x41; 0xfeff; 0x42|]
    (append (scalar 0x41) (text [|0xfeff; 0x42|]));
  check "C14" (equal a (ok "C14" (Utf16.of_units [|0x41; 0x4e2d; 0xd83d; 0xde00|])));
  check "C14" (not (equal (scalar 0xe9) (append b c)));
  check "C14" (not (equal (scalar 0x41) (scalar 0x61)));
  let left = append (append a b) c in
  check "C15" (equal left (append a (append b c)));
  expect "C15" (Array.append xs accent) left;
  expect "C15" xs a;
  expect "C15" [|0x65|] b;
  expect "C15" [|0x301|] c

let vectors = [
  "V01", [||], 0, 0, 0, 0;
  "V02", [|0x41; 0x42; 0x43|], 3, 3, 3, 3;
  "V03", [|0x4e2d; 0x6587|], 6, 2, 2, 2;
  "V04", [|smile|], 4, 2, 1, 1;
  "V05", accent, 3, 2, 2, 1;
  "V06", [|0x1f1e8; 0x1f1f3|], 8, 4, 2, 1;
  "V07", family, 25, 11, 7, 1;
  "V08", [|0x41; smile; 0x65; 0x301|], 8, 5, 4, 3;
  "V09", [|0xc2; 0xa3; 0x4e2d|], 7, 3, 3, 3;
  "V10", hello, 12, 8, 7, 7;
  "V11", expansion, 5, 3, 3, 3;
  "V12", [|0x39f; 0x3a3|], 4, 2, 2, 2;
  "V12", [|0x39f; 0x3a3; 0x391|], 6, 3, 3, 3;
  "V13", [|0xdf|], 2, 1, 1, 1;
  "V14", [|0x41; smile; 0x42; 0x43|], 7, 5, 4, 4;
  "V15", title, 8, 6, 6, 6;
  "V16", [|0|], 1, 1, 1, 1;
  "V17", [|13; 10|], 2, 2, 2, 1
]

let () =
  let t = text mixed in
  let walk step metric =
    let last = offset_to_int (end_offset metric t) in
    let rec visit move i delta c =
      let pos = off metric i in
      check "cursor offset" (Cursor.position c = Ok pos);
      check "cursor seek" (Result.bind (Cursor.at step t pos) Cursor.position =
                           Result.map (fun _ -> pos) (convert ~src:metric ~dst:Scalars t pos));
      if i = (if delta = 1 then last else 0) then (
        check "cursor end" (move c = None);
        c)
      else visit move (i + delta) delta (Option.get (move c))
    in
    let first = Cursor.start step t in
    let finish = visit Cursor.next 0 1 first in
    ignore (visit Cursor.previous last (-1) finish);
    check "cursor unchanged" (Cursor.position first = Ok (off metric 0))
  in
  walk Cursor.Bytes Bytes;
  walk Cursor.Units Units;
  walk Cursor.Scalars Scalars

let traversal t =
  let units = Utf16.to_units t in
  let cursor = ref (Cursor.start Units t) in
  let count = Utf16.fold_units (fun i u ->
      check "W15" (i < Array.length units && u = units.(i) &&
                   Cursor.unit_at !cursor = Some u);
      cursor := Option.get (Cursor.next !cursor);
      i + 1) 0 t in
  check "W15" (count = Array.length units && Cursor.unit_at !cursor = None)

let () =
  List.iter (fun (id, xs, b, u, s, g) ->
      let t = text xs in
      let size m n =
        check (id ^ " P01") (length_to_int (measure m t) = n &&
                             offset_to_int (end_offset m t) = n)
      in
      size Bytes b;
      size Units u;
      size Scalars s;
      let clusters = ref 0 in
      Grapheme.iter Scalars (fun _ -> incr clusters) t;
      check id (!clusters = g);
      let encoded = Utf8.encode t and units = Utf16.to_units t in
      check (id ^ " U01") (Bytes.length encoded = b);
      expect (id ^ " U01") xs (ok id (Utf8.decode encoded));
      expect (id ^ " U01 lossy") xs (Utf8.decode_lossy encoded);
      check (id ^ " W01") (Array.length units = u);
      expect (id ^ " W01") xs (ok id (Utf16.of_units units));
      expect (id ^ " W01 lossy") xs (Utf16.of_units_lossy units);
      traversal t;
      let mapped = Case.lowercase_mapped t in
      expect (id ^ " K06") xs (Case.source mapped);
      check (id ^ " K06") (equal (Case.output mapped) (Case.lowercase t))) vectors

module D = Utf8.Decoder

let partitions id input expected =
  let n = Bytes.length input in
  let run insert_empty chunks =
    let state = D.create () in
    let feed acc chunk =
      match D.feed state chunk with
      | Ok t -> Ok (append acc t)
      | Error e -> Error e
    in
    let rec loop acc chunks =
      let acc = if insert_empty then feed acc Bytes.empty else Ok acc in
      match acc, chunks with
      | Error e, _ -> Error e
      | Ok t, [] -> Result.map (fun () -> t) (D.finish state)
      | Ok t, chunk :: rest ->
          match feed t chunk with
          | Ok next -> loop next rest
          | Error e -> Error e
    in
    expect_result ("D15 " ^ id) expected (loop empty chunks)
  in
  let test chunks = run false chunks; run true chunks in
  let rec split i rev =
    if i = n then test (List.rev rev)
    else
      for j = i + 1 to n do
        split j (Bytes.sub input i (j - i) :: rev)
      done
  in
  if n <= 12 then split 0 []
  else begin
    test (List.init n (fun i -> Bytes.sub input i 1));
    for i = 1 to n - 1 do
      test [Bytes.sub input 0 i; Bytes.sub input i (n - i)]
    done
  end

let invalid8 n = Invalid_utf8 (off Bytes n)
let r = 0xfffd

let () =
  List.iter (fun (id, xs, _, _, _, _) ->
      partitions id (Utf8.encode (text xs)) (Ok xs)) vectors;
  let valid id xs octets =
    let b = bytes octets in
    check id (Bytes.equal (Utf8.encode (text xs)) b);
    expect id xs (ok id (Utf8.decode b));
    expect id xs (Utf8.decode_lossy b);
    partitions id b (Ok xs)
  in
  valid "U02" [|0x41; 0x4e2d; smile|] [|0x41; 0xe4; 0xb8; 0xad; 0xf0; 0x9f; 0x98; 0x80|];
  valid "U03" [|0x7f|] [|0x7f|];
  valid "U03" [|0x80|] [|0xc2; 0x80|];
  valid "U03" [|0x7ff|] [|0xdf; 0xbf|];
  valid "U03" [|0x800|] [|0xe0; 0xa0; 0x80|];
  valid "U04" [|0xd7ff|] [|0xed; 0x9f; 0xbf|];
  valid "U04" [|0xe000|] [|0xee; 0x80; 0x80|];
  valid "U04" [|0xffff|] [|0xef; 0xbf; 0xbf|];
  valid "U04" [|0x10000|] [|0xf0; 0x90; 0x80; 0x80|];
  valid "U04" [|0x10ffff|] [|0xf4; 0x8f; 0xbf; 0xbf|];
  valid "U13" [|r|] [|0xef; 0xbf; 0xbd|];
  let malformed id octets at xs =
    let b = bytes octets and error = Error (invalid8 at) in
    expect_result id error (Utf8.decode b);
    expect id xs (Utf8.decode_lossy b);
    partitions id b error
  in
  List.iter (fun n -> malformed "U05" [|n|] 0 [|r|]) [0x80; 0xbf; 0xff; 0xfe];
  malformed "U06" [|0xc0; 0xaf|] 0 [|r; r|];
  malformed "U06" [|0xe0; 0x80; 0xaf|] 0 [|r; r; r|];
  malformed "U06" [|0xf0; 0x80; 0x80; 0xaf|] 0 [|r; r; r; r|];
  malformed "U07" [|0xed; 0xa0; 0x80|] 0 [|r; r; r|];
  malformed "U07" [|0xed; 0xbf; 0xbf|] 0 [|r; r; r|];
  malformed "U08" [|0xf4; 0x90; 0x80; 0x80|] 0 [|r; r; r; r|];
  malformed "U08" [|0xf5; 0x80; 0x80; 0x80|] 0 [|r; r; r; r|];
  malformed "U09" [|0xc2|] 0 [|r|];
  malformed "U09" [|0xe4; 0xb8|] 0 [|r|];
  malformed "U09" [|0xf0; 0x9f; 0x98|] 0 [|r|];
  malformed "U10" [|0x41; 0xe2; 0x82; 0x42|] 1 [|0x41; r; 0x42|];
  malformed "U10" [|0x41; 0xf0; 0x9f; 0x42|] 1 [|0x41; r; 0x42|];
  malformed "U11" [|0xe2; 0x28; 0xa1|] 0 [|r; 0x28; r|];
  malformed "U11" [|0xc2; 0xc2; 0xa2|] 0 [|r; 0xa2|];
  malformed "U11" [|0xff; 0x41; 0xff|] 0 [|r; 0x41; r|];
  malformed "U12" [|0xe4; 0xb8; 0xad; 0xff; 0x80|] 3 [|0x4e2d; r; r|];
  List.iter (fun (xs, result) ->
      let t = text xs in
      partitions "U14" (Utf8.encode t) (Ok xs);
      expect "U14" result (Utf8.strip_initial_bom t))
    [[||], [||]; [|0x41|], [|0x41|]; [|0xfeff|], [||];
     [|0xfeff; 0xfeff; 0x41|], [|0xfeff; 0x41|]; [|0x41; 0xfeff|], [|0x41; 0xfeff|]];
  let original = bytes [|0xf0; 0x9f; 0x98; 0x80|] in
  let source = Bytes.copy original in
  let t = ok "U15" (Utf8.decode source) in
  Bytes.set source 0 'A';
  let exported = Utf8.encode t in
  check "U15" (Bytes.equal original exported);
  Bytes.set exported 0 'B';
  expect "U15" [|smile|] t;
  check "U15" (Bytes.equal original (Utf8.encode t))

let () =
  let closed state =
    List.iter (fun b -> check "D11 feed" (D.feed state b = Error Decoder_closed))
      [Bytes.empty; bytes [|0x41|]; bytes [|0xff|]];
    check "D11 finish" (D.finish state = Error Decoder_closed)
  in
  let finish id state =
    ok id (D.finish state);
    closed state
  in
  let feed id state input xs =
    expect id xs (ok id (D.feed state (bytes input)))
  in
  let stream id chunks =
    let state = D.create () in
    List.iter (fun (input, xs) -> feed id state input xs) chunks;
    finish id state
  in
  stream "D01" [];
  stream "D01" [[||], [||]; [||], [||]];
  stream "D02" [[|0xf0; 0x9f|], [||]; [|0x98; 0x80|], [|smile|]];
  stream "D03" [[|0x41; 0xe4|], [|0x41|]; [|0xb8|], [||];
                [|0xad; 0x42; 0xf0|], [|0x4e2d; 0x42|]; [|0x9f; 0x98|], [||];
                [|0x80|], [|smile|]];
  stream "D04" [[|0xef|], [||]; [|0xbb|], [||]; [|0xbf; 0x41|], [|0xfeff; 0x41|];
                [|0xef; 0xbb; 0xbf|], [|0xfeff|]];
  stream "D05" [[|0xe4|], [||]; [||], [||]; [|0xb8; 0xad|], [|0x4e2d|]];
  let reject id state input at =
    check id (D.feed state (bytes input) = Error (invalid8 at));
    closed state
  in
  let pending id =
    let state = D.create () in
    feed id state [|0x41; 0xf0; 0x9f|] [|0x41|];
    state
  in
  reject "D06" (pending "D06") [|0x41|] 1;
  let state = pending "D07" in
  check "D07" (D.finish state = Error (invalid8 1));
  closed state;
  List.iter (fun b -> reject "D08" (D.create ()) b 0)
    [[|0xe0; 0x80|]; [|0xed; 0xa0|]; [|0xf4; 0x90|]; [|0xff|]];
  let state = D.create () in
  let first = ok "D09" (D.feed state (bytes [|0x41|])) in
  reject "D09" state [|0x42; 0xff; 0x43|] 2;
  expect "D09" [|0x41|] first;
  let state = D.create () in
  feed "D10" state [|0xe4; 0xb8; 0xad|] [|0x4e2d|];
  feed "D10" state [|0xf0; 0x9f; 0x98; 0x80|] [|smile|];
  reject "D10" state [|0xc2; 0x41|] 7;
  let a = D.create () and b = D.create () in
  feed "D13" a [|0xe4|] [||];
  let buf = bytes [|0xf0; 0x9f|] in
  expect "D12" [||] (ok "D12" (D.feed b buf));
  Bytes.fill buf 0 2 'A';
  feed "D13" a [|0xb8; 0xad|] [|0x4e2d|];
  finish "D13" a;
  feed "D12" b [|0x98; 0x80|] [|smile|];
  finish "D13" b

let () =
  let invalid i = Invalid_utf16 (off Units i) in
  let bad i value = Invalid_unit { at = off Units i; value } in
  let one id first second expected =
    check id (Result.map Uchar.to_int (Utf16.scalar ~first ~second) = expected)
  in
  List.iter (fun n -> one "W02" n None (Ok n)) [0x41; 0xd7ff; 0xe000; 0xffff];
  List.iter (fun (hi, lo, n) ->
      let units = [|hi; lo|] in
      check "W01" (Utf16.to_units (scalar n) = units);
      expect "W01" [|n|] (ok "W01" (Utf16.of_units units));
      one "W03" hi (Some lo) (Ok n))
    [0xd83d, 0xde00, smile; 0xd800, 0xdc00, 0x10000; 0xdbff, 0xdfff, 0x10ffff];
  List.iter (fun (a, b) -> one "W04" a b (Error (invalid 0)))
    [0xd800, None; 0xdc00, None; 0xdc00, Some 0xd800;
     0xd800, Some 0x41; 0xd800, Some 0xd800];
  List.iter (fun b -> one "W05" 0x41 (Some b) (Error (invalid 1))) [0x42; 0xdc00];
  one "W06" (-1) None (Error (bad 0 (-1)));
  one "W06" 0x41 (Some 65536) (Error (bad 1 65536));
  let malformed id units error xs =
    check id (Utf16.of_units units = Error error);
    expect id xs (Utf16.of_units_lossy units)
  in
  List.iter (fun u -> malformed "W07" [|0x41; u|] (invalid 1) [|0x41; r|])
    [0xd800; 0xdc00];
  malformed "W08" [|0xd800; 0xd83d; 0xde00|] (invalid 0) [|r; smile|];
  malformed "W08" [|0xdc00; 0xd800|] (invalid 0) [|r; r|];
  malformed "W08" [|0xd800; 0x41; 0xdc00|] (invalid 0) [|r; 0x41; r|];
  List.iter (fun n -> malformed "W09" [|0x41; n|] (bad 1 n) [|0x41; r|])
    [-1; 65536; max_int; min_int];
  malformed "W10" [|0xd800; -1|] (invalid 0) [|r; r|];
  malformed "W10" [|-1; 0xd800|] (bad 0 (-1)) [|r; r|];
  malformed "W11" [|0xd83d; 0xde00; 0xdc00|] (invalid 2) [|smile; r|];
  let units = [|0x41; 0xd83d; 0xde00; 0x4e2d|] in
  let source = Array.copy units in
  let t = ok "W12" (Utf16.of_units source) in
  source.(0) <- 0;
  let exported = Utf16.to_units t in
  check "W12" (exported = units);
  exported.(3) <- 0;
  expect "W12" [|0x41; smile; 0x4e2d|] t;
  check "W12" (Utf16.to_units t = units);
  let seen = ref [] in
  Utf16.fold_units (fun () u -> seen := u :: !seen) () t;
  check "W13" (List.rev !seen = Array.to_list units);
  check "W13" (Utf16.fold_units (fun n _ -> n + 1) 7 t = 11);
  check "W13" (Utf16.fold_units (fun _ _ -> failwith "W13") 7 empty = 7);
  let a = Cursor.start Units (scalar smile) and b = Cursor.start Units t in
  let exhausted c =
    check "W14" (Cursor.unit_at c = None && Cursor.next c = None)
  in
  let read c u =
    check "W14" (Cursor.unit_at c = Some u);
    Option.get (Cursor.next c)
  in
  exhausted (Cursor.start Units empty);
  let low = read a 0xd83d in
  let b = read b 0x41 in
  exhausted (read low 0xde00);
  check "W14" (Cursor.unit_at a = Some 0xd83d);
  exhausted (read (read (read b 0xd83d) 0xde00) 0x4e2d);
  traversal (ok "W15" (Utf16.of_units (Array.init 40000 (fun i -> units.(i mod 4)))))

let () =
  let queries = ref [] in
  let query f = queries := f :: !queries in
  let indexed xs =
    let t = text xs in
    let index = Index.create t in
    query (fun () -> expect "P15" xs (Index.text index));
    t, index
  in
  let sample = indexed mixed in
  let conversion id (t, index) src dst n result =
    let pos = off src n in
    let test id actual = check id (Result.map offset_to_int actual = result) in
    test id (convert ~src ~dst t pos);
    query (fun () -> test ("P16 " ^ id) (Index.convert ~src ~dst index pos))
  in
  let boundaries m xs inside =
    let destinations id n result =
      let project dst f = conversion id sample m dst n (Result.map f result) in
      project Bytes (fun (b, _, _) -> b);
      project Units (fun (_, u, _) -> u);
      project Scalars (fun (_, _, s) -> s)
    in
    List.iter2 (fun n point -> destinations "P02" n (Ok point)) xs
      [0, 0, 0; 1, 1, 1; 5, 3, 2; 6, 4, 3];
    List.iter (fun n -> destinations "P03" n (Error Inside_scalar)) inside;
    let last = List.hd (List.rev xs) in
    List.iter (fun n -> destinations "P04" n (Error Out_of_bounds)) [last + 1; max_int]
  in
  boundaries Bytes [0; 1; 5; 6] [2; 3; 4];
  boundaries Units [0; 1; 3; 4] [2];
  boundaries Scalars [0; 1; 2; 3] [];
  let slicing id (t, index) m a b expected =
    let span = range m a b in
    expect_result id expected (slice m t span);
    query (fun () -> expect_result ("P16 " ^ id) expected (Index.slice m index span))
  in
  let blank = indexed [||] in
  let slices m middle last =
    slicing "P05" sample m 1 middle (Ok [|smile|]);
    List.iter (fun n -> slicing "P06" sample m n n (Ok [||])) [0; 1; middle; last];
    slicing "P06" sample m 0 last (Ok mixed);
    slicing "P06" blank m 0 0 (Ok [||])
  in
  slices Bytes 5 6;
  slices Units 3 4;
  slices Scalars 2 3;
  List.iter (fun (a, b) -> slicing "P07" sample Units a b (Error Inside_scalar))
    [2, 2; 1, 2; 2, 3];
  List.iter (fun (a, b) -> slicing "P08" sample Units a b (Error Out_of_bounds))
    [2, 5; 4, 5];
  slicing "P09" (indexed accent) Scalars 1 2 (Ok [|0x301|]);
  let ascii = indexed [|0x41; 0x42; 0x43|] and repeated = indexed (Array.make 32 smile) in
  conversion "P15" repeated Units Bytes 4 (Ok 8);
  conversion "P15" ascii Units Bytes 2 (Ok 2);
  slicing "P15" repeated Scalars 1 2 (Ok [|smile|]);
  conversion "V10" (indexed hello) Bytes Units 7 (Ok 3);
  let run f = f () in
  List.iter run (List.rev !queries);
  List.iter run !queries;
  let shuffled = Array.of_list !queries in
  let random = Random.State.make [|5293|] in
  for i = Array.length shuffled - 1 downto 1 do
    let j = Random.State.int random (i + 1) in
    let f = shuffled.(i) in
    shuffled.(i) <- shuffled.(j);
    shuffled.(j) <- f
  done;
  Array.iter run shuffled

let () =
  let xs = [|0x41; smile; 0x42; 0x43|] in
  let t = text xs in
  List.iteri (fun n k ->
      expect "P10" (Array.sub xs 0 k) (truncate ~max_bytes:(len Bytes n) t))
    [0; 1; 1; 1; 1; 2; 3; 4; 4];
  List.iteri (fun n k ->
      expect "P11" (Array.sub xs 0 k) (truncate ~max_units:(len Units n) t))
    [0; 1; 1; 2; 3; 4];
  let both b u = truncate ~max_bytes:(len Bytes b) ~max_units:(len Units u) in
  List.iter (fun (b, u, k) -> expect "P12" (Array.sub xs 0 k) (both b u t))
    [5, 2, 1; 4, 3, 1; 6, 3, 2; 0, 5, 0];
  expect "P13" [|0x65|] (truncate ~max_bytes:(len Bytes 1) (text accent));
  expect "P13" [||] (truncate ~max_units:(len Units 1) (scalar smile));
  expect "P13" xs (truncate t);
  expect "P13" [||] (truncate empty);
  expect "P14" (Array.make 160 0x41)
    (both 200 160 (append (text (Array.make 200 0x41)) (scalar smile)));
  expect "P14" (Array.make 50 smile) (both 200 160 (text (Array.make 50 smile)))

let () =
  let xs = [|0x65; 0x301; 0x4e2d; 0x1f469; 0x200d; 0x1f4bb; 0x2764; 0xfe0f|] in
  let t = text xs in
  check "P17 negative" (grapheme_length (-1) = Error (Negative (-1)) &&
                        column_length (-2) = Error (Negative (-2)));
  let clusters n = ok "graphemes" (grapheme_length n) in
  let columns n = ok "columns" (column_length n) in
  List.iter (fun (k, prefix) -> expect "P17" (Array.sub xs 0 k) prefix)
    [1, truncate ~max_scalars:(len Scalars 1) t;
     0, truncate ~preserve_graphemes:true ~max_bytes:(len Bytes 1) t;
     3, truncate ~preserve_graphemes:true ~max_scalars:(len Scalars 5) t;
     2, truncate ~max_graphemes:(clusters 1) t;
     3, truncate ~max_columns:(columns 4) t;
     6, truncate ~max_columns:(columns 6) t;
     8, truncate ~max_columns:(columns 7) t;
     0, truncate ~max_bytes:(len Bytes 1) ~max_graphemes:(clusters 1) t;
     3, truncate ~max_scalars:(len Scalars 5) ~max_columns:(columns 7) t]

let hangul = [|0x1100; 0x1161; 0x11a8|]

let () =
  let open Normalize in
  let normalize id forms input result =
    List.iter (fun form -> expect id result (apply form (text input))) forms
  in
  List.iter (fun xs -> normalize "N01" [NFC; NFD; NFKC; NFKD] xs xs)
    [[||]; [|0x41; 0x42|]; [|0|]; [|0xfeff|]];
  List.iter (fun (parts, composed) ->
      normalize "N02" [NFC; NFKC] parts [|composed|];
      normalize "N03" [NFD; NFKD] [|composed|] parts)
    [accent, 0xe9; hangul, 0xac01];
  List.iter (fun (n, parts) ->
      normalize "N04" [NFC; NFD] [|n|] [|n|];
      normalize "N04" [NFKC; NFKD] [|n|] parts)
    [0xfb01, [|0x66; 0x69|]; 0xff21, [|0x41|]; 0x2460, [|0x31|]];
  normalize "N05" [NFD] [|0x61; 0x315; 0x300|] [|0x61; 0x300; 0x315|];
  normalize "N05" [NFD] [|0x61; 0x301; 0x300|] [|0x61; 0x301; 0x300|];
  let joined = append (apply NFC (scalar 0x65)) (apply NFC (scalar 0x301)) in
  expect "N06" accent joined;
  expect "N06" [|0xe9|] (apply NFC joined)

let () =
  let open Case in
  List.iter (fun (xs, lower, upper) ->
      let t = text xs in
      expect "K01 lowercase" lower (lowercase t);
      expect "K01 uppercase" upper (uppercase t);
      expect "K01 fold" lower (fold t))
    [[||], [||], [||];
     [|0x41; 0x62|], [|0x61; 0x62|], [|0x41; 0x42|];
     [|0x4e2d|], [|0x4e2d|], [|0x4e2d|];
     [|smile|], [|smile|], [|smile|];
     [|0|], [|0|], [|0|]];
  List.iter (fun (xs, result) ->
      let t = text xs in
      expect "K02" result (lowercase t);
      expect "K02 mapped" result (output (lowercase_mapped t)))
    [[|0x39f; 0x3a3|], [|0x3bf; 0x3c2|];
     [|0x39f; 0x3a3; 0x391|], [|0x3bf; 0x3c3; 0x3b1|];
     [|0x3a3|], [|0x3c3|];
     [|0x39f; 0x3a3; 0x301|], [|0x3bf; 0x3c2; 0x301|];
     [|0x39f; 0x3a3; 0x301; 0x391|], [|0x3bf; 0x3c3; 0x301; 0x3b1|]];
  expect "K03" [|0x69|] (lowercase (scalar 0x49));
  expect "K03" [|0x69; 0x307|] (lowercase (scalar 0x130));
  List.iter (fun n -> expect "K03" [|0x49|] (uppercase (scalar n))) [0x69; 0x131];
  expect "K04" [|0x53; 0x53|] (uppercase (scalar 0xdf));
  expect "K04" [|0x46; 0x46; 0x49|] (uppercase (scalar 0xfb03));
  expect "K04" [|0x73; 0x73|] (fold (scalar 0xdf));
  expect "K04" [|0x66; 0x66; 0x69|] (fold (scalar 0xfb03));
  List.iter (fun n -> expect "K05" [|0x3c3|] (fold (scalar n))) [0x3a3; 0x3c3; 0x3c2];
  expect "K05" [|0x69; 0x307|] (fold (scalar 0x130));
  expect "K05" [|0xe9|] (fold (scalar 0xe9));
  expect "K05" accent (fold (text accent));
  let mapped xs = lowercase_mapped (text xs) in
  let twice = mapped expansion and once = mapped [|0x130; 0x78|] in
  let project ~mode metric mapped (bounds : _ span) =
    let output_span = ok "hit" (output_span ~start:bounds.start ~stop:bounds.stop) in
    project_to_source ~mode metric mapped ~output_span
    |> Result.map (fun hit ->
      let start, stop = source_offsets hit in
      ok "source" (span ~start ~stop))
  in
  let hit = ok "K07" (output_span ~start:(off Scalars 2) ~stop:(off Scalars 3)) in
  let original = ok "K07" (project_to_source ~mode:Exact Scalars
      (mapped [|0x130; 0x78; 0x79|]) ~output_span:hit) in
  expect "K07 original x" [|0x78|] (slice_source original);
  expect "K06" [|0x69; 0x307; 0x69; 0x307; 0x78|] (output twice);
  List.iter (fun mode ->
    check "K07 bytes" (project ~mode Bytes once (range Bytes 3 4) = Ok (range Bytes 2 3));
    check "K07 scalars" (project ~mode Scalars once (range Scalars 2 3) = Ok (range Scalars 1 2));
    check "K10 bytes" (project ~mode Bytes once (range Bytes 1 2) = Error Inside_scalar))
    [Cover; Exact];
  let projection id t a b cover exact =
    let test mode result =
      check id (Result.map endpoints (project ~mode Units t (range Units a b)) = result)
    in
    test Cover cover;
    test Exact exact
  in
  let both id t a b result = projection id t a b result result in
  let normalized xs = normalize_mapped Normalize.NFKC (mapped xs) in
  let search = remove_accents_mapped (normalized [|0x45; 0x301; 0x58; 0xfb03|]) in
  expect "K14" [|0x65; 0x78; 0x66; 0x66; 0x69|] (output search);
  let verify metric accent_stop x_stop ligature_stop =
    let hit mode a b = project ~mode metric search (range metric a b) in
    check "K14 accent" (hit Exact 0 1 = Ok (range metric 0 accent_stop));
    check "K14 x" (hit Exact 1 2 = Ok (range metric accent_stop x_stop));
    check "K14 partial" (hit Exact 2 3 = Error Inside_expansion);
    check "K14 cover" (hit Cover 2 3 = Ok (range metric x_stop ligature_stop));
    check "K14 whole" (hit Exact 2 5 = Ok (range metric x_stop ligature_stop))
  in
  verify Bytes 3 4 7;
  verify Units 2 3 4;
  verify Scalars 2 3 4;
  let reordered = normalized [|0x61; 0x327; 0x301|] in
  projection "K14" reordered 0 1 (Ok (0, 3)) (Error Inside_expansion);
  both "K14" reordered 0 2 (Ok (0, 3));
  both "K07" twice 4 5 (Ok (2, 3));
  both "K07" twice 0 2 (Ok (0, 1));
  both "K07" twice 0 5 (Ok (0, 3));
  projection "K08" once 0 1 (Ok (0, 1)) (Error Inside_expansion);
  projection "K08" once 1 2 (Ok (0, 1)) (Error Inside_expansion);
  projection "K08" once 1 3 (Ok (0, 2)) (Error Inside_expansion);
  projection "K09" twice 1 3 (Ok (0, 2)) (Error Inside_expansion);
  let emoji = mapped [|0x130; smile|] in
  both "K10" emoji 2 4 (Ok (1, 3));
  both "K10" emoji 2 3 (Error Inside_scalar);
  both "K10" emoji 3 3 (Error Inside_scalar);
  both "K10" emoji 3 5 (Error Out_of_bounds);
  both "K11" once 1 1 (Error Empty_match);
  both "K11" once 3 3 (Error Empty_match);
  both "K11" (mapped [||]) 0 0 (Error Empty_match);
  let plain = mapped [|0x41; 0x4e2d; smile|] in
  for a = 0 to 3 do
    for b = a + 1 to 4 do
      let expected = if a = 3 || b = 3 then Error Inside_scalar else Ok (a, b) in
      both "K12" plain a b expected
    done
  done

let () =
  let open Space in
  let policies id n ecma unicode =
    check id (is_space Ecmascript (Uchar.of_int n) = ecma);
    check id (is_space Unicode_white_space (Uchar.of_int n) = unicode)
  in
  for n = 9 to 13 do policies "S01" n true true done;
  for n = 0x2000 to 0x200a do policies "S01" n true true done;
  List.iter (fun n -> policies "S01" n true true)
    [0x20; 0xa0; 0x1680; 0x2028; 0x2029; 0x202f; 0x205f; 0x3000];
  policies "S02" 0xfeff true false;
  policies "S02" 0x85 false true;
  List.iter (fun n -> policies "S03" n false false)
    [0; 0x180e; 0x200b; 0x2060; 0x41; 0x4e2d; 0x301];
  List.iter (fun policy ->
      check "S02" (is_blank policy (scalar 0xfeff) = (policy = Ecmascript));
      check "S02" (is_blank policy (scalar 0x85) = (policy = Unicode_white_space));
      let t = text [|32; 32; 0x41; 32; 0x42; 32; 32|] in
      expect "S04" [|0x41; 32; 0x42; 32; 32|] (trim ~side:`Left policy t);
      expect "S04" [|32; 32; 0x41; 32; 0x42|] (trim ~side:`Right policy t);
      expect "S04" [|0x41; 32; 0x42|] (trim ~side:`Both policy t);
      expect "S04" [|0x41; 32; 0x42|] (trim policy t);
      List.iter (fun t ->
          check "S06" (is_blank policy t);
          expect "S06" [||] (trim policy t)) [empty; text [|9; 32; 0xa0|]];
      let t = text [|32; 0x200b; 32|] in
      check "S06" (not (is_blank policy t));
      expect "S06" [|0x200b|] (trim policy t)) [Ecmascript; Unicode_white_space];
  let t = text [|0xfeff; 0x41; 0x85|] in
  expect "S05" [|0x41; 0x85|] (trim Ecmascript t);
  expect "S05" [|0xfeff; 0x41|] (trim Unicode_white_space t)

let () =
  let clusters id m t boundaries =
    check id (Grapheme.count t = List.length boundaries - 1);
    let remaining = ref boundaries in
    Grapheme.iter m (fun span ->
        match !remaining with
        | a :: (b :: _ as rest) ->
            check id (endpoints span = (a, b));
            remaining := rest
        | _ -> failwith id) t;
    check id (List.length !remaining = 1)
  in
  let position c = Result.get_ok (Cursor.position c) in
  let step id m t n next prev =
    let pos = off m n in
    let read move =
      Result.map (fun c -> Option.map (fun p -> offset_to_int (position p)) (move c))
        (Cursor.at (Graphemes m) t pos)
    in
    check (id ^ " next") (read Cursor.next = next);
    check (id ^ " prev") (read Cursor.previous = prev)
  in
  let sample = text (Array.concat [[|0x41|]; family; [|0x42|]]) in
  let middle = Result.get_ok (Cursor.at (Graphemes Scalars) sample (off Scalars 2)) in
  let after = Option.get (Cursor.next middle) in
  let at_metric dst = Result.get_ok (convert ~src:Scalars ~dst sample (position after)) in
  check "G02 position" (at_metric Bytes = off Bytes 26 &&
                        at_metric Units = off Units 12 &&
                        position middle = off Scalars 2);
  check "G03 skip interior" (position (Option.get (Cursor.previous after)) =
                            off Scalars 1);
  let metric m boundaries =
    clusters "G01" m empty [0];
    step "G01" m empty 0 (Ok None) (Ok None);
    clusters "G02" m sample boundaries
  in
  metric Bytes [0; 1; 26; 27];
  metric Units [0; 1; 12; 13];
  metric Scalars [0; 1; 8; 9];
  step "G03" Scalars (text accent) 1 (Ok (Some 2)) (Ok (Some 0));
  let walk = step "G04" Units (text mixed) in
  walk 0 (Ok (Some 1)) (Ok None);
  walk 1 (Ok (Some 3)) (Ok (Some 0));
  walk 3 (Ok (Some 4)) (Ok (Some 1));
  walk 4 (Ok None) (Ok (Some 3));
  let invalid m n e = step "G05" m (scalar smile) n (Error e) (Error e) in
  List.iter (fun n -> invalid Bytes n Inside_scalar) [1; 2; 3];
  invalid Units 1 Inside_scalar;
  invalid Scalars 2 Out_of_bounds;
  let split id xs points = clusters id Scalars (text xs) points in
  split "G06" [|13; 10|] [0; 2];
  split "G06" [|13; 0x41; 10|] [0; 1; 2; 3];
  split "G06" [|0; 0x301|] [0; 1; 2];
  split "G07" [|0x1f1e6; 0x1f1e7; 0x1f1e8|] [0; 2; 3];
  split "G07" [|0x1f1e6; 0x1f1e7; 0x1f1e8; 0x1f1e9|] [0; 2; 4];
  List.iter (fun xs -> split "G08" xs [0; Array.length xs])
    [[|0x1f44d; 0x1f3fd|]; [|0x2708; 0xfe0f|]; [|0x31; 0xfe0f; 0x20e3|];
     hangul; [|0x915; 0x94d; 0x937|]];
  split "G09" [|0x301; 0x300; 0x41|] [0; 2; 3];
  split "G09" [|0x600; 0x41|] [0; 2]

let run () = print_endline "Moji shared vectors passed"
