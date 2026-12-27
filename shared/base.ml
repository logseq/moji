type t = int array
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

let measure : type u. u metric -> t -> int = fun metric text ->
  match metric with
  | Scalars -> Array.length text
  | _ -> Array.fold_left (fun n cp -> checked_add n (width metric cp)) 0 text

let end_offset = measure
let of_scalar u = [| Uchar.to_int u |]
let iter f = Array.iter (fun cp -> f (Uchar.of_int cp))
let append a b =
  if checked_add (Array.length a) (Array.length b) > Sys.max_array_length then
    invalid_arg "Moji.append";
  Array.append a b

let equal a b = Array.length a = Array.length b && Array.for_all2 Int.equal a b

let locate : type u. u metric -> t -> int -> (int, error) result =
 fun metric text pos ->
  let rec loop i remaining =
    if remaining = 0 then Ok i
    else if i = Array.length text then Error Out_of_bounds
    else
      let w = width metric text.(i) in
      if remaining < w then Error Inside_scalar else loop (i + 1) (remaining - w)
  in
  match metric with
  | Scalars -> if pos > Array.length text then Error Out_of_bounds else Ok pos
  | _ -> loop 0 pos

let ( let* ) = Result.bind

let convert : type a b. src:a metric -> dst:b metric -> t -> int -> (int, error) result =
 fun ~src ~dst text pos ->
  let* stop = locate src text pos in
  let rec loop i n =
    if i = stop then Ok n
    else
      let w = width dst text.(i) in
      if n > max_int - w then Error Overflow else loop (i + 1) (n + w)
  in
  match dst with Scalars -> Ok stop | _ -> loop 0 0

let extract text locate { start; stop } =
  let* last = locate stop in
  let* first = locate start in
  Ok (Array.sub text first (last - first))

let slice metric text = extract text (locate metric text)

let scalar_prefix ?max_bytes ?max_units ?max_scalars text =
  let size = Array.length text in
  let limit = min size (Option.value ~default:size max_scalars) in
  let rec loop i bytes units =
    if i = limit then i
    else
      let cp = text.(i) in
      let b = if Option.is_some max_bytes then width Bytes cp else 0 in
      let u = if Option.is_some max_units then width Units cp else 0 in
      if b > bytes || u > units then i
      else loop (i + 1) (bytes - b) (units - u)
  in
  match max_bytes, max_units with
  | None, None -> limit
  | _ -> loop 0 (Option.value ~default:0 max_bytes) (Option.value ~default:0 max_units)

module Index = struct
  type index = { text : t; bytes : int array; units : int array }

  let boundaries metric text =
    let n = ref 0 in
    Array.map (fun cp -> n := checked_add !n (width metric cp); !n) text

  let create text = { text; bytes = boundaries Bytes text; units = boundaries Units text }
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
    | Scalars -> locate Scalars index.text
    | Bytes -> find index.bytes
    | Units -> find index.units

  let convert : type a b. src:a metric -> dst:b metric -> index -> int -> (int, error) result =
   fun ~src ~dst index pos ->
    let* i = locate src index pos in
    if i = 0 then Ok 0
    else match dst with
    | Scalars -> Ok i
    | Bytes -> Ok index.bytes.(i - 1)
    | Units -> Ok index.units.(i - 1)

  let slice metric index = extract index.text (locate metric index)
end
