open Base

let finish_output b =
  try Ok (Storage.contents b) with Invalid_argument _ -> Error Overflow

module Utf8 = struct
  type prefix =
    | Ready
    | Pending of {
        value : int;
        consumed : int;
        remaining : int;
        low : int;
        high : int;
      }

  let scan ~lossy ~offset prefix bytes =
    let n = Bytes.length bytes in
    let output = Storage.create () in
    let emit = Storage.add output in
    let phase = ref prefix in
    let i = ref 0 in
    let exception Malformed of error in
    let reject at =
      if lossy then emit 0xfffd
      else if at > max_int - offset then
        raise (Malformed (Invalid_utf8_in_chunk at))
      else raise (Malformed (Invalid_utf8 (offset + at)))
    in
    let start value remaining low high =
      phase := Pending { value; consumed = 1; remaining; low; high }
    in
    try
      while !i < n do
        let b = Bytes.get_uint8 bytes !i in
        match !phase with
        | Ready ->
            (if b < 0x80 then emit b
             else if b < 0xc2 then reject !i
             else if b <= 0xdf then start (b land 0x1f) 1 0x80 0xbf
             else if b <= 0xef then
               start (b land 0x0f) 2
                 (if b = 0xe0 then 0xa0 else 0x80)
                 (if b = 0xed then 0x9f else 0xbf)
             else if b <= 0xf4 then
               start (b land 7) 3
                 (if b = 0xf0 then 0x90 else 0x80)
                 (if b = 0xf4 then 0x8f else 0xbf)
             else reject !i);
            incr i
        | Pending p ->
            if b < p.low || b > p.high then (
              reject (!i - p.consumed);
              phase := Ready)
            else (
              let value = (p.value lsl 6) lor (b land 0x3f) in
              if p.remaining = 1 then (
                emit value;
                phase := Ready)
              else
                phase := Pending {
                  value; consumed = p.consumed + 1; remaining = p.remaining - 1;
                  low = 0x80; high = 0xbf;
                };
              incr i)
      done;
      (match !phase with Pending _ when lossy -> emit 0xfffd | _ -> ());
      if n > max_int - offset then Error Overflow
      else Result.map (fun text -> text, !phase) (finish_output output)
    with Malformed error -> Error error

  module Decoder = struct
    type state = (int * prefix) option ref

    let create_at offset : state = ref (Some (offset, Ready))
    let create () = create_at 0

    let feed state bytes =
      match !state with
      | None -> Error Decoder_closed
      | Some (offset, prefix) ->
          match scan ~lossy:false ~offset prefix bytes with
          | Error error ->
              state := None;
              Error error
          | Ok (text, pending) ->
              state := Some (offset + Bytes.length bytes, pending);
              Ok text

    let finish state =
      let previous = !state in
      state := None;
      match previous with
      | None -> Error Decoder_closed
      | Some (_, Ready) -> Ok ()
      | Some (offset, Pending p) -> Error (Invalid_utf8 (offset - p.consumed))
  end

  let decode bytes =
    let state = Decoder.create () in
    let ( let* ) = Result.bind in
    let* text = Decoder.feed state bytes in
    let* () = Decoder.finish state in
    Ok text

  let decode_lossy bytes =
    match scan ~lossy:true ~offset:0 Ready bytes with
    | Ok (text, _) -> text
    | Error _ -> invalid_arg "Utf8.decode_lossy"

  let encode text =
    let bytes = Bytes.create (measure Bytes text) in
    let i = ref 0 in
    let put b =
      Bytes.set_uint8 bytes !i b;
      incr i
    in
    iter_cp (fun u ->
      let size = width Bytes u in
      if size = 1 then put u
      else (
        let lead = match size with 2 -> 0xc0 | 3 -> 0xe0 | _ -> 0xf0 in
        put (lead lor (u lsr (6 * (size - 1))));
        for j = size - 2 downto 0 do
          put (0x80 lor ((u lsr (6 * j)) land 0x3f))
        done)) text;
    bytes

  let strip_initial_bom text =
    if Storage.length text > 0 && Storage.get text 0 = 0xfeff then
      let n = host_width 0xfeff in
      Storage.sub text n (Storage.length text - n)
    else text
end

module Utf16 = struct
  let valid u = u >= 0 && u <= 0xffff
  let high u = u >= 0xd800 && u <= 0xdbff
  let low u = u >= 0xdc00 && u <= 0xdfff
  let combine h l = 0x10000 + ((h - 0xd800) lsl 10) + (l - 0xdc00)

  let scalar ~first ~second =
    if not (valid first) then Error (Invalid_unit { at = 0; value = first })
    else if high first then
      match second with
      | Some l when low l -> Ok (Uchar.of_int (combine first l))
      | _ -> Error (Invalid_utf16 0)
    else if low first then Error (Invalid_utf16 0)
    else
      match second with
      | None -> Ok (Uchar.of_int first)
      | Some value when not (valid value) -> Error (Invalid_unit { at = 1; value })
      | Some _ -> Error (Invalid_utf16 1)

  let read ~lossy units =
    let n = Array.length units in
    let output = Storage.create () in
    let rec loop i =
      if i = n then finish_output output
      else
        let u = units.(i) in
        if high u && i + 1 < n && low units.(i + 1) then (
          Storage.add output (combine u units.(i + 1));
          loop (i + 2))
        else if valid u && not (high u || low u) then (
          Storage.add output u;
          loop (i + 1))
        else if lossy then (
          Storage.add output 0xfffd;
          loop (i + 1))
        else if valid u then Error (Invalid_utf16 i)
        else Error (Invalid_unit { at = i; value = u })
    in
    loop 0

  let of_units units = read ~lossy:false units
  let of_units_lossy units = Result.get_ok (read ~lossy:true units)

  type cursor = { text : t; mutable index : int; mutable pending : int option }

  let cursor text = { text; index = 0; pending = None }

  let take_unit c =
    match c.pending with
    | Some _ as unit ->
        c.pending <- None;
        unit
    | None when c.index = Storage.length c.text -> None
    | None ->
        let u = Storage.get c.text c.index in
        c.index <- c.index + host_width u;
        if u < 0x10000 then Some u
        else (
          c.pending <- Some (0xdc00 lor (u land 0x3ff));
          Some (0xd800 + ((u - 0x10000) lsr 10)))

  let fold_units f init text =
    let c = cursor text in
    let rec loop acc =
      match take_unit c with None -> acc | Some u -> loop (f acc u)
    in
    loop init

  let to_units text =
    let c = cursor text in
    Array.init (measure Units text) (fun _ -> Option.get (take_unit c))
end
