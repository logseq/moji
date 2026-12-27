open Moji_core

let check_capacity () =
  let open Base in
  let module D = Codecs.Utf8.Decoder in
  let fail state chunk expected =
    assert (D.feed state (Bytes.of_string chunk) = Error expected);
    assert (D.finish state = Error Decoder_closed)
  in
  fail (D.create_at max_int) "A" Overflow;
  fail (D.create_at max_int) "\xc2" Overflow;
  fail (D.create_at max_int) "\xff" (Invalid_utf8 max_int);
  let state = D.create_at (max_int - 1) in
  assert (D.feed state (Bytes.of_string "\xc2") = Ok [||]);
  fail state "A" (Invalid_utf8 (max_int - 1));
  fail (D.create_at max_int) "A\xff" (Invalid_utf8_in_chunk 1);
  match checked_add max_int 1 with
  | exception Invalid_argument _ -> ()
  | _ -> failwith "unrepresentable count"

let () =
  Vectors.run ();
  Platform.check_strings ();
  Parity.run ();
  check_capacity ();
  Properties.run ();
  Conformance.run Platform.read_lines;
  print_endline "Moji acceptance passed"
