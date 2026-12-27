type t = string
type utf8
type utf16
type scalar

type _ metric =
  | Bytes : utf8 metric
  | Units : utf16 metric
  | Scalars : scalar metric

type 'u offset = int
type 'u length = int
type 'u span = { start : 'u offset; stop : 'u offset }

type error =
  | Negative of int
  | Overflow
  | Invalid_utf8 of utf8 offset
  | Invalid_utf8_in_chunk of utf8 offset
  | Invalid_utf16 of utf16 offset
  | Invalid_unit of { at : utf16 offset; value : int }
  | Empty_match
  | Reversed
  | Out_of_bounds
  | Inside_scalar
  | Inside_expansion
  | Decoder_closed

let unicode_version = "17.0.0"
let nonnegative n = if n < 0 then Error (Negative n) else Ok n
let offset_of_int _ = nonnegative
let length_of_int = offset_of_int
let offset_to_int n = n
let length_to_int n = n

let advance pos len =
  if len > max_int - pos then Error Overflow else Ok (pos + len)

let checked_add a b =
  if b > max_int - a then invalid_arg "Moji: overflow" else a + b

let distance ~start ~stop = if start > stop then Error Reversed else Ok (stop - start)
let span ~start ~stop = if start > stop then Error Reversed else Ok { start; stop }

let width : type u. u metric -> int -> int = fun metric cp ->
  match metric with
  | Scalars -> 1
  | Units -> if cp < 0x10000 then 1 else 2
  | Bytes ->
      if cp < 0x80 then 1 else if cp < 0x800 then 2
      else if cp < 0x10000 then 3 else 4

let host_width cp = if Storage.utf8 then width Bytes cp else width Units cp

let iter_cp f text =
  let rec loop i =
    if i < Storage.length text then (
      let cp = Storage.get text i in
      f cp;
      loop (i + host_width cp))
  in
  loop 0

let of_scalars a =
  let b = Storage.create () in
  Array.iter (Storage.add b) a;
  Storage.contents b

let scalars text =
  let a = Dynarray.create () in
  iter_cp (Dynarray.add_last a) text;
  Dynarray.to_array a

let is_host : type u. u metric -> bool = function
  | Bytes -> Storage.utf8
  | Units -> not Storage.utf8
  | Scalars -> false

let measure metric text =
  if is_host metric then Storage.length text
  else
    let n = ref 0 in
    iter_cp (fun cp -> n := checked_add !n (width metric cp)) text;
    !n

let end_offset = measure
let of_scalar u = of_scalars [| Uchar.to_int u |]
let iter f = iter_cp (fun cp -> f (Uchar.of_int cp))
let append a b = a ^ b
let equal = String.equal

let ( let* ) = Result.bind

let convert ~src ~dst text pos =
  let rec loop i remaining n =
    if remaining = 0 then (if n < 0 then Error Overflow else Ok n)
    else if i = Storage.length text then Error Out_of_bounds
    else
      let cp = Storage.get text i in
      let w = width src cp and d = width dst cp in
      if remaining < w then Error Inside_scalar
      else loop (i + host_width cp) (remaining - w)
          (if n < 0 || n > max_int - d then -1 else n + d)
  in
  loop 0 pos 0

let locate src = convert ~src ~dst:Scalars

let extract text locate { start; stop } =
  let* last = locate stop in
  let* first = locate start in
  Ok (Storage.sub text first (last - first))

let slice metric text =
  let locate = if Storage.utf8 then convert ~src:metric ~dst:Bytes text
    else convert ~src:metric ~dst:Units text in
  extract text locate

let scalar_prefix ?max_bytes ?max_units ?(max_scalars = max_int) text =
  let rec loop i count bytes units =
    if count = max_scalars || i = Storage.length text then i
    else
      let cp = Storage.get text i in
      let b = if Option.is_some max_bytes then width Bytes cp else 0 in
      let u = if Option.is_some max_units then width Units cp else 0 in
      if b > bytes || u > units then i
      else loop (i + host_width cp) (count + 1) (bytes - b) (units - u)
  in
  if max_bytes = None && max_units = None && max_scalars = max_int then Storage.length text
  else loop 0 0 (Option.value ~default:0 max_bytes) (Option.value ~default:0 max_units)

module Index = struct
  type index = { text : t; bytes : int array; units : int array }

  let boundaries metric text size =
    let ends = Array.make size 0 in
    let i = ref 0 and pos = ref 0 in
    iter_cp (fun cp ->
      pos := checked_add !pos (width metric cp);
      ends.(!i) <- !pos;
      incr i) text;
    ends

  let create text =
    let size = measure Scalars text in
    { text; bytes = boundaries Bytes text size; units = boundaries Units text size }

  let offset ends i = if i = 0 then 0 else ends.(i - 1)

  let text index = index.text

  let find ends pos =
    let rec search lo hi =
      if lo >= hi then Error Inside_scalar
      else
        let mid = lo + (hi - lo) / 2 in
        let p = ends.(mid) in
        if p = pos then Ok (mid + 1)
        else if p < pos then search (mid + 1) hi else search lo mid
    in
    let n = Array.length ends in
    if pos = 0 then Ok 0
    else if n = 0 || pos > ends.(n - 1) then Error Out_of_bounds
    else search 0 n

  let locate : type u. u metric -> index -> int -> (int, error) result =
   fun metric index ->
    match metric with
    | Scalars -> fun pos -> if pos > Array.length index.units then Error Out_of_bounds else Ok pos
    | Bytes -> find index.bytes
    | Units -> find index.units

  let convert : type a b. src:a metric -> dst:b metric -> index -> int -> (int, error) result =
   fun ~src ~dst index pos ->
    let* i = locate src index pos in
    match dst with
    | Scalars -> Ok i
    | Bytes -> Ok (offset index.bytes i)
    | Units -> Ok (offset index.units i)

  let slice metric index =
    let locate = if Storage.utf8 then convert ~src:metric ~dst:Bytes index
      else convert ~src:metric ~dst:Units index in
    extract index.text locate
end
