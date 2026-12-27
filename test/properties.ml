open Moji

let check name condition = if not condition then failwith name
let ok = Result.get_ok
let at metric n = ok (offset_of_int metric n)
let range start stop = ok (span ~start ~stop)
let empty = ok (Utf8.decode Bytes.empty)
let scalar cp = of_scalar (Uchar.of_int cp)

let scalars text =
  let rev = ref [] in
  iter (fun u -> rev := Uchar.to_int u :: !rev) text;
  List.rev !rev

let checksum = ref 0
let record n = checksum := (!checksum * 257 + n) mod 1_000_003

let random =
  let seed = ref 5293 in
  fun bound ->
    seed := (!seed * 25173 + 13849) land 0xffff;
    (!seed lxor (!seed lsr 8)) mod bound

let choose a = a.(random (Array.length a))

let round_trip text =
  let bytes = Utf8.encode text and units = Utf16.to_units text in
  check "UTF-8 round trip" (equal text (ok (Utf8.decode bytes)));
  check "UTF-16 round trip" (equal text (ok (Utf16.of_units units)));
  check "byte count" (Bytes.length bytes = length_to_int (measure Bytes text));
  check "unit count" (Array.length units = length_to_int (measure Units text));
  Bytes.iter (fun b -> record (Char.code b)) bytes;
  Array.iter record units

let domain () =
  for cp = 0 to 0x10ffff do
    if cp < 0xd800 || cp > 0xdfff then
      let text = scalar cp in
      if scalars text <> [cp] then failwith (Printf.sprintf "iter U+%04X" cp);
      round_trip text
  done

let prefixes width cps =
  let p = Array.make (Array.length cps + 1) 0 in
  Array.iteri (fun i cp -> p.(i+1) <- p.(i) + width cp) cps;
  p

let byte_width cp = Uchar.utf_8_byte_length (Uchar.of_int cp)
let unit_width cp = if cp < 0x10000 then 1 else 2

let coordinates text cps bytes units =
  let n = Array.length cps and index = Index.create text in
  let positions metric starts = Array.map (at metric) starts in
  let b = positions Bytes bytes and u = positions Units units in
  let s = Array.init (n+1) (at Scalars) in
  let conversions src dst from into =
    Array.iteri (fun i pos ->
      check "convert" (convert ~src ~dst text pos = Ok into.(i));
      check "index convert" (Index.convert ~src ~dst index pos = Ok into.(i)))
      from
  in
  conversions Bytes Units b u;
  conversions Units Bytes u b;
  conversions Scalars Units s u;
  conversions Units Scalars u s;
  conversions Scalars Bytes s b;
  conversions Bytes Scalars b s;
  let part metric points i j =
    let bounds = range points.(i) points.(j) in
    let result = ok (slice metric text bounds) in
    check "index slice" (equal result (ok (Index.slice metric index bounds)));
    result
  in
  for i = 0 to n do
    let left = part Scalars s 0 i in
    for j = i to n do
      let mid = part Scalars s i j in
      check "scalar slice" (scalars mid = Array.to_list (Array.sub cps i (j-i)));
      check "byte slice" (equal mid (part Bytes b i j));
      check "unit slice" (equal mid (part Units u i j));
      check "reassemble" (equal text (append left (append mid (part Scalars s j n))))
    done
  done

let limits text cps bytes units =
  let n = Array.length cps in
  let test b u =
    let cut = truncate ?max_bytes:(Option.map (fun x -> ok (length_of_int Bytes x)) b)
        ?max_units:(Option.map (fun x -> ok (length_of_int Units x)) u) in
    let fits i = bytes.(i) <= Option.value b ~default:max_int
              && units.(i) <= Option.value u ~default:max_int in
    let result = cut text in
    let k = length_to_int (measure Scalars result) in
    check "longest prefix" (k <= n && fits k && (k = n || not (fits (k+1))));
    check "prefix content" (scalars result = Array.to_list (Array.sub cps 0 k));
    check "truncate twice" (equal result (cut result))
  in
  let b = Some (random (bytes.(n)+2)) in
  let u = Some (random (units.(n)+2)) in
  test b None;
  test None u;
  test b u

let check_decoding label expected error strict lossy =
  check (label ^ " lossy") (scalars lossy = expected);
  List.iter record expected;
  match error, strict with
  | None, Ok t -> check (label ^ " strict") (equal t lossy)
  | Some e, Error actual -> check (label ^ " first error") (actual = e)
  | _ -> failwith label

let stream bytes =
  let n = Bytes.length bytes in
  let rec reference i acc error =
    if i = n then List.rev acc, error
    else
      let d = Bytes.get_utf_8_uchar bytes i in
      let error =
        if error = None && not (Uchar.utf_decode_is_valid d)
        then Some (Invalid_utf8 (at Bytes i)) else error in
      reference (i + Uchar.utf_decode_length d)
        (Uchar.to_int (Uchar.utf_decode_uchar d) :: acc) error
  in
  let expected, error = reference 0 [] None in
  let whole = Utf8.decode bytes in
  check_decoding "UTF-8" expected error whole (Utf8.decode_lossy bytes);
  let module D = Utf8.Decoder in
  let state = D.create () in
  let rec chunks i acc =
    check "empty chunk" (equal empty (ok (D.feed state Bytes.empty)));
    if i = n then Result.map (fun () -> acc) (D.finish state)
    else
      let len = min (n-i) (1 + random 7) in
      match D.feed state (Bytes.sub bytes i len) with
      | Ok t -> chunks (i+len) (append acc t)
      | Error e -> Error e
  in
  match whole, chunks 0 empty with
  | Ok x, Ok y -> check "chunk output" (equal x y)
  | Error e, Error f -> check "absolute error" (e = f)
  | _ -> failwith "chunk validity"

let unit_array a =
  let n = Array.length a in
  let rec loop i acc error =
    if i = n then List.rev acc, error
    else
      let x = a.(i) in
      let invalid e =
        loop (i+1) (0xfffd :: acc) (if error = None then Some e else error)
      in
      if x < 0 || x > 0xffff then invalid (Invalid_unit { at = at Units i; value = x })
      else if x < 0xd800 || x > 0xdfff then loop (i+1) (x :: acc) error
      else if x <= 0xdbff && i+1 < n && a.(i+1) >= 0xdc00 && a.(i+1) <= 0xdfff then
        let cp = 0x10000 + (x - 0xd800) * 1024 + a.(i+1) - 0xdc00 in
        loop (i+2) (cp :: acc) error
      else invalid (Invalid_utf16 (at Units i))
  in
  let expected, error = loop 0 [] None in
  check_decoding "UTF-16" expected error (Utf16.of_units a) (Utf16.of_units_lossy a)

let verify_projection cps mapped output_cps origins =
  let n = Array.length origins in
  check "mapped output" (scalars (Case.output mapped) = Array.to_list output_cps);
  let verify metric width =
    let points = prefixes width output_cps and source = prefixes width cps in
    for i = 0 to n-1 do
      let first = ref (Array.length cps) and last = ref 0 in
      for j = i+1 to n do
        let a, b = origins.(j-1) in
        first := min !first a;
        last := max !last b;
        let outside = ref false in
        Array.iteri (fun k (a, b) ->
          if (k < i || k >= j) && a < !last && b > !first then outside := true)
          origins;
        let output_span = ok (Case.output_span ~start:(at metric points.(i))
            ~stop:(at metric points.(j))) in
        let project mode =
          Case.project_to_source ~mode metric mapped ~output_span
          |> Result.map (fun hit -> let a, b = Case.source_offsets hit in range a b)
        in
        let cover = Ok (range (at metric source.(!first)) (at metric source.(!last))) in
        let exact = if !outside then Error Inside_expansion else cover in
        if project Case.Cover <> cover then failwith (Printf.sprintf "cover [%d,%d)" i j);
        if project Case.Exact <> exact then failwith (Printf.sprintf "exact [%d,%d)" i j)
      done
    done
  in
  verify Bytes byte_width;
  verify Units unit_width;
  verify Scalars (fun _ -> 1)

let projection text cps =
  let output = scalars (Case.lowercase text) in
  List.iter record output;
  let origins = Array.to_list cps
    |> List.mapi (fun i cp -> if cp = 0x130 then [i,i+1; i,i+1] else [i,i+1])
    |> List.concat |> Array.of_list in
  verify_projection cps (Case.lowercase_mapped text) (Array.of_list output) origins

let search_projection () =
  (* Each fragment starts with a starter so its expected output is independent
     of its neighbors. Tag each output scalar with its local source interval. *)
  let fragments = [|
    [0xfb03], [0x66,0,1; 0x66,0,1; 0x69,0,1], [0x66,0,1; 0x66,0,1; 0x69,0,1];
    [0x130], [0x69,0,1; 0x307,0,1], [0x69,0,1];
    [0x41;0x327;0x301], [0xe1,0,3; 0x327,1,2], [0x61,0,3];
    [0x51;0x315;0x301;0x327],
      [0x71,0,1; 0x327,3,4; 0x301,2,3; 0x315,1,2], [0x71,0,4];
    [0x1f600], [0x1f600,0,1], [0x1f600,0,1];
  |] in
  let run parts =
    let cps = List.concat_map (fun (src, _, _) -> src) parts |> Array.of_list in
    let text = Array.fold_left (fun acc cp -> append acc (scalar cp)) empty cps in
    let nfkc = Case.lowercase_mapped text |> Case.normalize_mapped Normalize.NFKC in
    let verify mapped select =
      let base = ref 0 in
      let tagged = List.concat_map (fun (src, normalized, stripped) ->
        let offset = !base in
        base := offset + List.length src;
        List.map (fun (cp,a,b) -> cp, (offset+a, offset+b))
          (select normalized stripped)) parts in
      let output, origins = Array.split (Array.of_list tagged) in
      verify_projection cps mapped output origins
    in
    verify nfkc (fun x _ -> x);
    verify (Case.remove_accents_mapped nfkc) (fun _ y -> y)
  in
  run (Array.to_list fragments);
  for i = 1 to 128 do
    try run (List.init (1 + random 8) (fun _ -> choose fragments))
    with Failure why -> failwith (Printf.sprintf "search sample %d: %s" i why)
  done

let clusters metric text =
  let open Grapheme in
  let open Cursor in
  let position m c = Result.get_ok (Cursor.position m c) in
  let first = start Graphemes text in
  let cursor = ref first and seen = ref 0 in
  check "first" (previous first = None);
  iter metric (fun {start; stop} ->
    check "partition" (position metric !cursor = start && offset_to_int stop > offset_to_int start);
    let after = Option.get (next !cursor) in
    check "forward" (position metric after = stop);
    check "backward" (position metric (Option.get (previous after)) = start);
    record (offset_to_int stop);
    incr seen;
    cursor := after) text;
  check "count" (!seen = count text);
  check "last" (position metric !cursor = end_offset metric text && next !cursor = None);
  check "immutable" (offset_to_int (position metric first) = 0)

let sample cps =
  let text = Array.fold_left (fun acc cp -> append acc (scalar cp)) empty cps in
  check "visits" (scalars text = Array.to_list cps);
  check "scalar count" (length_to_int (measure Scalars text) = Array.length cps);
  round_trip text;
  let bytes = prefixes byte_width cps and units = prefixes unit_width cps in
  limits text cps bytes units;
  if Array.length cps <= 32 then begin
    coordinates text cps bytes units;
    projection text cps;
    clusters Bytes text;
    clusters Units text;
    clusters Scalars text
  end;
  List.iter (fun policy ->
    let trimmed = Space.trim policy text in
    check "trim twice" (equal trimmed (Space.trim policy trimmed));
    check "blank" (equal trimmed empty = Space.is_blank policy text);
    List.iter record (scalars trimmed))
    [Space.Ecmascript; Space.Unicode_white_space];
  let encoded = Utf8.encode text in
  stream encoded;
  unit_array (Utf16.to_units text);
  stream (Bytes.cat encoded (choose [|Bytes.of_string "\xc2"; Bytes.of_string "\xe4\xb8";
                                     Bytes.of_string "\xf0\x9f\x98"|]))

let random_scalar () =
  if random 3 = 0 then
    let plane = random 17 in
    let cp = plane * 65536 + random 65536 in
    if cp >= 0xd800 && cp <= 0xdfff then 0 else cp
  else choose [|0; 0x41; 0x20; 0x85; 0xfeff; 0x130; 0x301; 0x3a3; 0x4e2d;
                0x200d; 0x1f600; 0x1f1fa; 0x1f1f8; 0x915; 0x94d; 0x10400|]

let run () =
  domain ();
  clusters Bytes (Result.get_ok (Utf16.of_units (Array.make 65536 65)));
  sample [||];
  sample [|0; 0x130; 0x130; 0x10400; 0x4e2d; 0x301; 0x3a3|];
  sample (Array.make 2048 0x301);
  for i = 1 to 256 do
    try
      sample (Array.init (i mod 25) (fun _ -> random_scalar ()));
      stream (Bytes.init (i mod 61) (fun _ -> Char.chr (random 256)));
      unit_array (Array.init (i mod 47) (fun _ ->
        if random 3 = 0 then random 65536
        else choose [|-1; 65536; 0xd800; 0xdc00; 0xdbff; 0xdfff; 0; 0x41|]))
    with Failure why -> failwith (Printf.sprintf "sample %d: %s" i why)
  done;
  search_projection ();
  Printf.printf "R01-R09 checksum %d\n" !checksum
