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

  let decompose compatibility emit cp =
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
    expand cp

  let reorder scalar text =
    let start = ref 0 in
    let sort stop =
      if stop - !start > 1 then
        Array.stable_sort_sub
          (fun a b -> Int.compare (Data.ccc (scalar a)) (Data.ccc (scalar b)))
          text !start (stop - !start)
    in
    Array.iteri (fun i cp ->
      if Data.ccc (scalar cp) = 0 then (sort i; start := i + 1)) text;
    sort (Array.length text)

  let compose_pair a b =
    let l = a - l_base and v = b - v_base in
    let s = a - s_base and t = b - t_base in
    if l >= 0 && l < l_count && v >= 0 && v < v_count then
      Some (s_base + (l * v_count + v) * t_count)
    else if s >= 0 && s < s_count && s mod t_count = 0 && t > 0 && t < t_count then
      Some (a + t)
    else Data.compose a b

  let compose scalar combine text =
    let starter = ref (-1) and previous = ref 0 and used = ref 0 in
    Array.iter (fun item ->
      let cp = scalar item in
      let cls = Data.ccc cp in
      let combined =
        if !starter >= 0 && (!previous = 0 || !previous < cls) then
          compose_pair (scalar text.(!starter)) cp
        else None
      in
      match combined with
      | Some c -> text.(!starter) <- combine text.(!starter) item c
      | None ->
          if cls = 0 then starter := !used;
          previous := cls;
          text.(!used) <- item;
          incr used) text;
    if !used = Array.length text then text else Array.sub text 0 !used

  let transform ~scalar ~replace ~combine form text =
    let parts = Dynarray.create () in
    let compatibility = form = NFKC || form = NFKD in
    Array.iter (fun item ->
      decompose compatibility
        (fun cp -> Dynarray.add_last parts (replace item cp)) (scalar item)) text;
    let result = Dynarray.to_array parts in
    reorder scalar result;
    match form with
    | NFC | NFKC -> compose scalar combine result
    | NFD | NFKD -> result

  let apply form text =
    transform ~scalar:Fun.id ~replace:(fun _ cp -> cp)
      ~combine:(fun _ _ cp -> cp) form text
end

module Case = struct
  type origins = Lowercase of int array | Ranges of scalar span array
  type coordinates = Scan | Indexed of int array * int array
  type mapped = {
    source : t;
    output : t;
    origins : origins;
    bytes : coordinates option Atomic.t;
    units : coordinates option Atomic.t;
  }

  let mapped source output origins =
    { source; output; origins; bytes = Atomic.make None; units = Atomic.make None }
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
    mapped source output (Lowercase (Dynarray.to_array owners))

  let annotated m =
    Array.mapi (fun i cp ->
      let origin = match m.origins with
        | Lowercase a -> { start = a.(i); stop = a.(i) + 1 }
        | Ranges a -> a.(i)
      in
      cp, origin) m.output

  let collect m items =
    let output, ranges = Array.split items in
    mapped m.source output (Ranges ranges)

  let union a b = { start = min a.start b.start; stop = max a.stop b.stop }
  let combine (_, a) (_, b) cp = cp, union a b

  let normalize form =
    Normalize.transform ~scalar:fst ~replace:(fun (_, origin) cp -> cp, origin)
      ~combine form

  let normalize_mapped form m = collect m (normalize form (annotated m))

  let remove_accents_mapped m =
    let parts = normalize Normalize.NFD (annotated m) in
    let used = ref 0 in
    Array.iter (fun ((cp, _) as item) ->
      if Data.ccc cp = 0 then (
        parts.(!used) <- item;
        incr used)
      else if !used > 0 then (
        let i = !used - 1 in
        parts.(i) <- combine parts.(i) item (fst parts.(i)))) parts;
    collect m (Normalize.compose fst combine (Array.sub parts 0 !used))

  let original mode origins start stop =
    match origins with
    | Lowercase owners ->
        let splits i =
          i > 0 && i < Array.length owners && owners.(i - 1) = owners.(i)
        in
        if mode = Exact && (splits start || splits stop) then Error Inside_expansion
        else Ok { start = owners.(start); stop = owners.(stop - 1) + 1 }
    | Ranges ranges ->
        let cover = ref ranges.(start) in
        for i = start + 1 to stop - 1 do
          cover := union !cover ranges.(i)
        done;
        let rec overlaps i limit =
          i < limit &&
          ((ranges.(i).start < !cover.stop && !cover.start < ranges.(i).stop)
           || overlaps (i + 1) limit)
        in
        if mode = Exact &&
           (overlaps 0 start || overlaps stop (Array.length ranges))
        then Error Inside_expansion
        else Ok !cover

  type 'u output_span = 'u span
  type 'u source_span = { text : t; origin : scalar span; bounds : 'u span }

  let output_span = span

  let coordinates : type u. u metric -> mapped -> coordinates = fun metric m ->
    let cached slot =
      match Atomic.get slot with
      | Some index -> index
      | None ->
          let index =
            try Indexed (Index.boundaries metric m.output, Index.boundaries metric m.source)
            (* A full count can overflow even when the requested prefix fits. *)
            with Invalid_argument _ -> Scan
          in
          Atomic.set slot (Some index);
          index
    in
    match metric with
    | Scalars -> Scan
    | Bytes -> cached m.bytes
    | Units -> cached m.units

  let project_to_source ~mode metric m ~output_span:span =
    let ( let* ) = Result.bind in
    let index, source_offset =
      match coordinates metric m with
      | Scan ->
          convert ~src:metric ~dst:Scalars m.output,
          convert ~src:Scalars ~dst:metric m.source
      | Indexed (output, source) ->
          Index.find output, (fun i -> Ok (if i = 0 then 0 else source.(i - 1)))
    in
    let* stop = index span.stop in
    let* start = index span.start in
    if start = stop then Error Empty_match
    else
      let* origin = original mode m.origins start stop in
      let* start = source_offset origin.start in
      let* stop = source_offset origin.stop in
      Ok { text = m.source; origin; bounds = { start; stop } }

  let source_offsets hit = hit.bounds.start, hit.bounds.stop

  let slice_source { text; origin; _ } =
    Array.sub text origin.start (origin.stop - origin.start)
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

  let count text =
    let n = ref 0 in
    iter Scalars (fun _ -> incr n) text;
    !n

  type cursor = {
    index : Index.index;
    ends : int array;
    scalar : int;
    completed : int;
  }

  let cursor text scalar =
    let ends = Dynarray.create () and completed = ref 0 in
    iter Scalars (fun span ->
      Dynarray.add_last ends span.stop;
      if span.stop <= scalar then incr completed) text;
    { index = Index.create text; ends = Dynarray.to_array ends;
      scalar; completed = !completed }

  let start text = cursor text 0

  let at metric text offset =
    let* scalar = locate metric text offset in
    try Ok (cursor text scalar) with Invalid_argument _ -> Error Overflow

  let position metric c =
    Result.get_ok (Index.convert ~src:Scalars ~dst:metric c.index c.scalar)

  let boundary_at c n = if n = 0 then 0 else c.ends.(n - 1)

  let next c =
    if c.completed = Array.length c.ends then None
    else Some { c with scalar = c.ends.(c.completed); completed = c.completed + 1 }

  let prev c =
    if c.scalar = 0 then None
    else
      let completed =
        if boundary_at c c.completed = c.scalar then c.completed - 1 else c.completed
      in
      Some { c with scalar = boundary_at c completed; completed }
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

let truncate ?(preserve_graphemes = false) ?max_bytes ?max_units ?max_scalars ?max_graphemes ?max_columns text =
  let limit = scalar_prefix ?max_bytes ?max_units ?max_scalars text in
  let prefix n = if n = Array.length text then text else Array.sub text 0 n in
  match max_graphemes, max_columns with
  | None, None when not preserve_graphemes -> prefix limit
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
