open Moji

let time name f =
  Printf.printf "begin %s\n%!" name;
  Platform.collect ();
  let before = Platform.heap () and allocated = Platform.allocated () in
  let start = Platform.now () in
  let result = f () in
  let seconds = Platform.now () -. start in
  let bytes = Platform.allocated () -. allocated in
  Platform.collect ();
  Printf.printf "end %s seconds=%.6f retained_delta=%.0f allocated=%.0f\n%!"
    name seconds (Platform.heap () -. before) bytes;
  result

let make n units =
  Array.init n (fun i -> units.(i mod Array.length units))
  |> Utf16.of_units |> Result.get_ok

let traversal label text =
  let test suffix = time (label ^ suffix) in
  let expected = test "/array" (fun () -> Utf16.to_units text) in
  let visit i u = assert (u = expected.(i)); i + 1 in
  let n = Array.length expected in
  assert (test "/fold" (fun () -> Utf16.fold_units visit 0 text) = n);
  test "/visit" (fun () ->
      let i = ref 0 in
      Utf16.fold_units (fun () u -> i := visit !i u) () text;
      assert (!i = n));
  let scan limit =
    let c = ref (Cursor.start Units text) in
    for i = 0 to limit - 1 do
      ignore (visit i (Option.get (Cursor.unit_at !c)));
      c := Option.get (Cursor.next !c)
    done;
    if limit = n then assert (Cursor.unit_at !c = None)
  in
  test "/early" (fun () -> scan (min 64 n));
  test "/full" (fun () -> scan n)

let index text =
  let n = length_to_int (measure Scalars text) in
  let pos i = Result.get_ok (offset_of_int Scalars i) in
  let rng = Random.State.make [|42|] in
  let spans = Array.init 10000 (fun _ ->
      let start = Random.State.int rng (n - 32) in
      let endpoint i = Result.get_ok (convert ~src:Scalars ~dst:Bytes text (pos i)) in
      Result.get_ok (span ~start:(endpoint start)
                       ~stop:(endpoint (start + Random.State.int rng 33)))) in
  let idx = time "index/build" (fun () -> Index.create text) in
  let query f = Array.map (fun s -> Result.get_ok (f s.start), Result.get_ok (f s.stop)) spans in
  let direct = time "direct/query" (fun () -> query (convert ~src:Bytes ~dst:Scalars text)) in
  let indexed = time "index/query" (fun () -> query (Index.convert ~src:Bytes ~dst:Scalars idx)) in
  assert (direct = indexed);
  let copy f = Array.map (fun s -> Result.get_ok (f s)) spans in
  let a = time "direct/slice" (fun () -> copy (slice Bytes text)) in
  let b = time "index/slice" (fun () -> copy (Index.slice Bytes idx)) in
  let c = time "copy" (fun () ->
      Array.map (fun (start, stop) -> Result.get_ok (slice Scalars text (Result.get_ok (span ~start ~stop)))) direct) in
  assert (Array.for_all2 equal a b && Array.for_all2 equal a c)

let casing label text =
  let lower = time (label ^ "/plain") (fun () -> Case.lowercase text) in
  let mapping = time (label ^ "/mapping") (fun () -> Case.lowercase_mapped text) in
  assert (equal lower (Case.output mapping))

let exact_batch n =
  let text = make (2 * n) [|0x45; 0x301|] in
  let pos i = Result.get_ok (offset_of_int Scalars i) in
  let mapped = Case.lowercase_mapped text
      |> Case.normalize_mapped Normalize.NFKC
      |> Case.remove_accents_mapped in
  time ("exact/" ^ string_of_int n) (fun () ->
      for i = 0 to n - 1 do
        let output_span = Result.get_ok
            (Case.output_span ~start:(pos i) ~stop:(pos (i + 1))) in
        let hit = Result.get_ok
            (Case.project_to_source ~mode:Case.Exact Scalars mapped ~output_span) in
        assert (Case.source_offsets hit = (pos (2 * i), pos (2 * i + 2)))
      done)

let stream text =
  let bytes = Utf8.encode text in
  let n = Bytes.length bytes in
  let whole = time "stream/whole" (fun () -> Result.get_ok (Utf8.decode bytes)) in
  assert (equal whole text);
  let feed name size =
    time name (fun () ->
        let state = Utf8.Decoder.create () and i = ref 0 and out = ref 0 in
        while !i < n do
          let len = min (size !i) (n - !i) in
          let part = Result.get_ok (Utf8.Decoder.feed state (Bytes.sub bytes !i len)) in
          let encoded = Utf8.encode part in
          for j = 0 to Bytes.length encoded - 1 do
            assert (Bytes.get encoded j = Bytes.get bytes !out);
            incr out
          done;
          i := !i + len
        done;
        assert (Utf8.Decoder.finish state = Ok () && !out = n))
  in
  Printf.printf "stream bytes=%d\n%!" n;
  feed "stream/single" (fun _ -> 1);
  feed "stream/4096" (fun _ -> 4096);
  feed "stream/irregular" (fun i -> 1 + i mod 7919)

let () =
  List.iter exact_batch [4096; 8192; 16384];
  let mixed = [|65; 0x4e2d; 0xd83d; 0xde00|] in
  List.iter (fun n ->
      List.iter (fun (name, pattern) ->
          traversal (name ^ "/" ^ string_of_int n) (make n pattern))
        ["ascii", [|65|]; "cjk", [|0x4e2d|]; "astral", [|0xd83d;0xde00|]; "mixed", mixed])
    [4096; 65536];
  index (make 16384 mixed);
  casing "ascii" (make 65536 [|65|]);
  casing "expansion" (make 65536 [|0x130|]);
  casing "sigma" (make 65536 [|0x39f; 0x3a3; 0x301; 32|]);
  stream (make 524288 mixed)
