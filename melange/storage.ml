let utf8 = false
let length = Js.String.length
let sub text start n = Js.String.slice ~start ~end_:(start + n) text
let get text index = Option.get (Js.String.codePointAt ~index text)

(* Bound the argument count of each String.fromCodePoint call. *)
type builder = { chunk : int Dynarray.t; parts : string Dynarray.t }

let create () = { chunk = Dynarray.create (); parts = Dynarray.create () }

let flush b =
  if not (Dynarray.is_empty b.chunk) then (
    Dynarray.add_last b.parts (Js.String.fromCodePointMany (Dynarray.to_array b.chunk));
    Dynarray.clear b.chunk)

let add b cp =
  Dynarray.add_last b.chunk cp;
  if Dynarray.length b.chunk = 4096 then flush b

let contents b =
  if Dynarray.is_empty b.parts then
    Js.String.fromCodePointMany (Dynarray.to_array b.chunk)
  else (
    flush b;
    try Js.Array.join ~sep:"" (Dynarray.to_array b.parts)
    with Js.Exn.Error _ -> invalid_arg "Moji: string too long")

let previous text i =
  let last = get text (i - 1) in
  if last >= 0xdc00 && last <= 0xdfff then i - 2 else i - 1
