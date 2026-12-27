open Base
module Data = Unicode_data

module Normalize = struct
  type form = NFC | NFD | NFKC | NFKD

  let s_base = 0xac00
  let l_base = 0x1100
  let v_base = 0x1161
  let t_base = 0x11a7
  let l_count = 19
  let v_count = 21
  let t_count = 28
  let n_count = v_count * t_count
  let s_count = l_count * n_count

  let decompose compatibility text =
    let result = Dynarray.create () in
    let emit = Dynarray.add_last result in
    let rec expand cp =
      let s = cp - s_base in
      if s >= 0 && s < s_count then (
        emit (l_base + s / n_count);
        emit (v_base + s mod n_count / t_count);
        let t = s mod t_count in
        if t <> 0 then emit (t_base + t))
      else if not (Data.canonical cp expand ||
                   (compatibility && Data.compatibility cp expand)) then
        emit cp
    in
    Array.iter expand text;
    Dynarray.to_array result

  let reorder text =
    let start = ref 0 in
    let sort stop =
      if stop - !start > 1 then
        Array.stable_sort_sub
          (fun a b -> Int.compare (Data.ccc a) (Data.ccc b))
          text !start (stop - !start)
    in
    Array.iteri (fun i cp ->
      if Data.ccc cp = 0 then (sort i; start := i + 1)) text;
    sort (Array.length text)

  let compose_pair a b =
    let l = a - l_base and v = b - v_base in
    let s = a - s_base and t = b - t_base in
    if l >= 0 && l < l_count && v >= 0 && v < v_count then
      Some (s_base + (l * v_count + v) * t_count)
    else if s >= 0 && s < s_count && s mod t_count = 0 && t > 0 && t < t_count then
      Some (a + t)
    else Data.compose a b

  let compose text =
    let starter = ref (-1) and previous = ref 0 and used = ref 0 in
    Array.iter (fun cp ->
      let cls = Data.ccc cp in
      let combined =
        if !starter >= 0 && (!previous = 0 || !previous < cls) then
          compose_pair text.(!starter) cp
        else None
      in
      match combined with
      | Some c -> text.(!starter) <- c
      | None ->
          if cls = 0 then starter := !used;
          previous := cls;
          text.(!used) <- cp;
          incr used) text;
    if !used = Array.length text then text else Array.sub text 0 !used

  let apply form text =
    let result = decompose (form = NFKC || form = NFKD) text in
    reorder result;
    match form with
    | NFC | NFKC -> compose result
    | NFD | NFKD -> result
end

module Case = struct
  type mapped = { source : t; output : t; owners : int array }
  type projection = Cover | Exact

  let source m = m.source
  let output m = m.output

  let final_sigma text i =
    let rec cased j step =
      if j < 0 || j >= Array.length text then false
      else if Data.case_ignorable text.(j) <> 0 then cased (j + step) step
      else Data.cased text.(j) <> 0
    in
    cased (i - 1) (-1) && not (cased (i + 1) 1)

  type operation = Lower | Upper | Fold

  let map ?owners operation text =
    let mapping = match operation with
      | Lower -> Data.lower
      | Upper -> Data.upper
      | Fold -> Data.fold
    in
    let result = Dynarray.create () in
    let emit cp = Dynarray.add_last result cp in
    Array.iteri (fun i cp ->
      let start = Dynarray.length result in
      if operation = Lower && cp = 0x03a3 && final_sigma text i then emit 0x03c2
      else if not (mapping cp emit) then emit cp;
      match owners with
      | None -> ()
      | Some indices ->
          for _ = start to Dynarray.length result - 1 do
            Dynarray.add_last indices i
          done) text;
    Dynarray.to_array result

  let lowercase text = map Lower text
  let uppercase text = map Upper text
  let fold text = map Fold text

  let lowercase_mapped source =
    let owners = Dynarray.create () in
    let output = map ~owners Lower source in
    { source; output; owners = Dynarray.to_array owners }

  let project ~mode m span =
    let ( let* ) = Result.bind in
    let index = convert ~src:Units ~dst:Scalars m.output in
    let* stop = index span.stop in
    let* start = index span.start in
    let splits i =
      i > 0 && i < Array.length m.owners && m.owners.(i - 1) = m.owners.(i)
    in
    if start = stop then Error Empty_match
    else if mode = Exact && (splits start || splits stop) then Error Inside_expansion
    else
      let units = convert ~src:Scalars ~dst:Units m.source in
      let* start = units m.owners.(start) in
      let* stop = units (m.owners.(stop - 1) + 1) in
      Ok { start; stop }
end

module Space = struct
  type policy = Ecmascript | Unicode_white_space

  let matches policy cp =
    match policy with
    | Ecmascript when cp = 0xfeff -> true
    | Ecmascript when cp = 0x85 -> false
    | Ecmascript | Unicode_white_space -> Data.white_space cp <> 0

  let is_space policy c = matches policy (Uchar.to_int c)
  let is_blank policy text = Array.for_all (matches policy) text

  let trim ?(side = `Both) policy text =
    let first = ref 0 and last = ref (Array.length text) in
    if side <> `Right then
      while !first < !last && matches policy text.(!first) do incr first done;
    if side <> `Left then
      while !last > !first && matches policy text.(!last - 1) do decr last done;
    Array.sub text !first (!last - !first)
end

module Grapheme = struct
  open Data

  type indic = Unlinked | Base_consonant | Linked
  type emoji = Plain | Pictograph | Joined

  let boundary prev curr indic emoji odd_ri cp =
    match prev, curr with
    | CR, LF -> false
    | (CR | LF | Control), _ | _, (CR | LF | Control) -> true
    | L, (L | V | LV | LVT) | (LV | V), (V | T) | (LVT | T), T -> false
    | _, (Extend | ZWJ | SpacingMark) | Prepend, _ -> false
    | _, _ when indic = Linked && incb cp = InCB_Consonant -> false
    | _, _ when emoji = Joined && pictographic cp <> 0 -> false
    | Regional_Indicator, Regional_Indicator -> not odd_ri
    | _ -> true

  let iter metric (visit : _ span -> unit) text =
    let indic = ref Unlinked and emoji = ref Plain and odd_ri = ref false in
    let prev = ref Other and start = ref 0 and pos = ref 0 in
    let finish () =
      visit { start = !start; stop = !pos };
      start := !pos
    in
    Array.iteri (fun i cp ->
      let curr = gcb cp in
      if i > 0 && boundary !prev curr !indic !emoji !odd_ri cp then finish ();
      indic := (match incb cp with
        | InCB_Consonant -> Base_consonant
        | InCB_Extend -> !indic
        | InCB_Linker when !indic <> Unlinked -> Linked
        | InCB_Linker | Independent -> Unlinked);
      emoji := (match !emoji, curr with
        | Pictograph, Extend -> Pictograph
        | Pictograph, ZWJ -> Joined
        | _ -> if pictographic cp <> 0 then Pictograph else Plain);
      odd_ri := curr = Regional_Indicator && not !odd_ri;
      prev := curr;
      pos := checked_add !pos (width metric cp)) text;
    if !pos > 0 then finish ()

  let seek forward metric text offset =
    match convert ~src:metric ~dst:Scalars text offset with
    | Error e -> Error e
    | Ok target ->
        let exception Found of int in
        try
          iter Scalars (fun span ->
            if forward && span.stop > target then raise (Found span.stop)
            else if not forward && span.stop >= target && target > 0 then
              raise (Found span.start)) text;
          Ok None
        with Found i ->
          Result.map Option.some (convert ~src:Scalars ~dst:metric text i)

  let next metric = seek true metric
  let prev metric = seek false metric
end

type grapheme
type column

let grapheme_length = nonnegative
let column_length = nonnegative

let cluster_columns text { start; stop } =
  let rec loop i columns =
    if i = stop then columns
    else match Data.cell_width text.(i) with
      | Wide -> 2
      | Emoji_variant when i + 1 < stop && text.(i + 1) = 0xfe0f -> 2
      | Narrow | Emoji_variant -> loop (i + 1) 1
      | Zero -> loop (i + 1) columns
  in
  loop start 0

let truncate ?max_bytes ?max_units ?max_scalars ?max_graphemes ?max_columns text =
  let limit = scalar_prefix ?max_bytes ?max_units ?max_scalars text in
  let prefix n = if n = Array.length text then text else Array.sub text 0 n in
  match max_graphemes, max_columns with
  | None, None -> prefix limit
  | _ ->
      let remaining = ref (Option.value ~default:max_int max_graphemes) in
      let columns = ref (Option.value ~default:0 max_columns) in
      let exception Cut of int in
      try
        Grapheme.iter Scalars (fun span ->
          if span.stop > limit || !remaining = 0 then raise (Cut span.start);
          decr remaining;
          if Option.is_some max_columns then (
            let cost = cluster_columns text span in
            if cost > !columns then raise (Cut span.start);
            columns := !columns - cost)) text;
        text
      with Cut n -> prefix n
