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
      ~combine:(fun _ _ cp -> cp) form (scalars text) |> of_scalars
end

module Case = struct
  type origins =
    | Lowercase of int array
    | Ranges of {
        spans : scalar span array;
        starts : int array;
        stops : int array;
      }
  type coordinates = Scan | Indexed of int array
  type slots = { bytes : coordinates option Atomic.t; units : coordinates option Atomic.t }
  type mapped = {
    source : t;
    output : t;
    origins : origins;
    source_index : slots;
    output_index : slots;
  }

  let slots () = { bytes = Atomic.make None; units = Atomic.make None }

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
    let text = scalars text in
    let mapping = match operation with
      | Lower -> Data.lower
      | Upper -> Data.upper
      | Fold -> Data.fold
    in
    let result = Storage.create () in
    Array.iteri (fun i cp ->
      let emit value =
        Storage.add result value;
        Option.iter (fun indices -> Dynarray.add_last indices i) owners
      in
      if operation = Lower && cp = 0x03a3 && final_sigma text i then emit 0x03c2
      else if not (mapping cp emit) then emit cp) text;
    Storage.contents result

  let lowercase text = map Lower text
  let uppercase text = map Upper text
  let fold text = map Fold text

  let lowercase_mapped source =
    let owners = Dynarray.create () in
    let output = map ~owners Lower source in
    { source; output; origins = Lowercase (Dynarray.to_array owners);
      source_index = slots (); output_index = slots () }

  let annotated m =
    Array.mapi (fun i cp ->
      let origin = match m.origins with
        | Lowercase a -> { start = a.(i); stop = a.(i) + 1 }
        | Ranges r -> r.spans.(i)
      in
      cp, origin) (scalars m.output)

  let collect m items =
    let output, spans = Array.split items in
    let n = length_to_int (measure Scalars m.source) in
    let starts = Array.make n 0 and stops = Array.make n 0 in
    Array.iter (fun { start; stop } ->
        starts.(start) <- starts.(start) + 1;
        stops.(stop - 1) <- stops.(stop - 1) + 1) spans;
    for i = 1 to n - 1 do
      starts.(i) <- starts.(i) + starts.(i - 1);
      stops.(i) <- stops.(i) + stops.(i - 1)
    done;
    { m with output = of_scalars output; origins = Ranges { spans; starts; stops };
             output_index = slots () }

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
    | Ranges { spans; starts; stops } ->
        let cover = ref spans.(start) in
        for i = start + 1 to stop - 1 do
          cover := union !cover spans.(i)
        done;
        (* Count spans starting before the cover ends, excluding those ending
           at or before its start. All selected spans intersect the cover,
           so any excess is an outside overlap, even after reordering. *)
        let overlaps () =
          let before = if !cover.start = 0 then 0 else stops.(!cover.start - 1) in
          starts.(!cover.stop - 1) - before > stop - start
        in
        if mode = Exact && overlaps ()
        then Error Inside_expansion
        else Ok !cover

  type 'u output_span = 'u span
  type 'u source_span = {
    text : t;
    index : slots;
    origin : scalar span;
    bounds : 'u span;
  }

  let output_span = span

  let coordinates : type u. u metric -> slots -> t -> coordinates =
   fun metric slots text ->
    let cached slot =
      match Atomic.get slot with
      | Some index -> index
      | None ->
          let index =
            try Indexed (Index.boundaries metric text (measure Scalars text))
            (* A requested prefix can fit even when the full index cannot. *)
            with Invalid_argument _ -> Scan
          in
          Atomic.set slot (Some index);
          index
    in
    match metric with
    | Scalars -> Scan
    | Bytes -> cached slots.bytes
    | Units -> cached slots.units

  let output_position : type u. u metric -> mapped -> int -> (int, error) result =
   fun metric m ->
    match metric with
    | Scalars ->
        let n = match m.origins with
          | Lowercase a -> Array.length a
          | Ranges r -> Array.length r.spans
        in
        fun i -> if i > n then Error Out_of_bounds else Ok i
    | Bytes | Units ->
        match coordinates metric m.output_index m.output with
        | Indexed ends -> Index.find ends
        | Scan -> convert ~src:metric ~dst:Scalars m.output

  let source_position : type u. u metric -> slots -> t -> int -> (int, error) result =
   fun metric slots text ->
    match metric with
    | Scalars -> fun i -> Ok i
    | Bytes | Units ->
        match coordinates metric slots text with
        | Indexed ends -> fun i -> Ok (Index.offset ends i)
        | Scan -> convert ~src:Scalars ~dst:metric text

  let project_to_source ~mode metric m ~output_span:span =
    let index = output_position metric m in
    let* stop = index span.stop in
    let* start = index span.start in
    if start = stop then Error Empty_match
    else
      let* origin = original mode m.origins start stop in
      let source_offset = source_position metric m.source_index m.source in
      let* start = source_offset origin.start in
      let* stop = source_offset origin.stop in
      Ok { text = m.source; index = m.source_index; origin; bounds = { start; stop } }

  let source_offsets hit = hit.bounds.start, hit.bounds.stop

  let slice_source { text; index; origin; _ } =
    let position = if Storage.utf8 then source_position Bytes index text
      else source_position Units index text in
    Result.get_ok (extract text position origin)
end

module Space = struct
  type policy = Ecmascript | Unicode_white_space

  let matches policy cp =
    match policy with
    | Ecmascript when cp = 0xfeff -> true
    | Ecmascript when cp = 0x85 -> false
    | Ecmascript | Unicode_white_space -> Data.white_space cp <> 0

  let is_space policy c = matches policy (Uchar.to_int c)
  let is_blank policy text =
    let exception Non_space in
    try iter_cp (fun cp -> if not (matches policy cp) then raise Non_space) text; true
    with Non_space -> false

  let trim ?(side = `Both) policy text =
    let first = ref (Storage.length text) and last = ref 0 and pos = ref 0 in
    iter_cp (fun cp ->
      let stop = !pos + host_width cp in
      if not (matches policy cp) then (
        first := min !first !pos;
        last := stop);
      pos := stop) text;
    let start = if side = `Right then 0 else !first in
    let stop = if side = `Left then !pos else !last in
    Storage.sub text start (max 0 (stop - start))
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
    iter_cp (fun cp ->
      let curr = gcb cp in
      if !pos > 0 && boundary !prev curr !indic !emoji !odd_ri cp then finish ();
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
end

type grapheme

module Cursor = struct
  type (_, _) step =
    | Bytes : (utf8, utf8) step
    | Units : (utf16, utf16) step
    | Scalars : (scalar, scalar) step
    | Graphemes : 'u metric -> (grapheme, 'u) step

  (* Coordinates refer to the containing scalar's start; part counts
     bytes or code units already crossed within that scalar. *)
  type point = { text : t; bytes : int; units : int; scalar : int; part : int }

  let host p = if Storage.utf8 then p.bytes else p.units

  type clusters = {
    index : Index.index;
    ends : int array;
    scalar : int;
    completed : int;
  }

  let clusters text scalar =
    let ends = Dynarray.create () and completed = ref 0 in
    Grapheme.iter Scalars (fun span ->
      Dynarray.add_last ends span.stop;
      if span.stop <= scalar then incr completed) text;
    { index = Index.create text; ends = Dynarray.to_array ends;
      scalar; completed = !completed }

  type (_, _) cursor =
    | Point : 'u metric * point -> ('u, 'u) cursor
    | Cluster : 'u metric * clusters -> (grapheme, 'u) cursor

  let make : type s u. (s, u) step -> point -> (s, u) cursor = fun step p ->
    match step with
    | Bytes -> Point (Bytes, p)
    | Units -> Point (Units, p)
    | Scalars -> Point (Scalars, p)
    | Graphemes m -> Cluster (m, clusters p.text p.scalar)

  let origin text = { text; bytes = 0; units = 0; scalar = 0; part = 0 }
  let start step text = make step (origin text)

  let advance p cp =
    { text = p.text; bytes = checked_add p.bytes (width Bytes cp);
      units = checked_add p.units (width Units cp); scalar = p.scalar + 1; part = 0 }

  let coordinate : type s u. (s, u) step -> u metric = function
    | Bytes -> Bytes
    | Units -> Units
    | Scalars -> Scalars
    | Graphemes m -> m

  let at step text offset =
    let metric = coordinate step in
    let rec seek p remaining =
      if remaining = 0 then Ok (make step p)
      else if host p = Storage.length text then Error Out_of_bounds
      else
        let cp = Storage.get text (host p) in
        let size = width metric cp in
        if remaining < size then Error Inside_scalar
        else seek (advance p cp) (remaining - size)
    in
    try seek (origin text) offset with Invalid_argument _ -> Error Overflow

  let position : type s u. (s, u) cursor -> (int, error) result = function
    | Cluster (metric, c) -> Index.convert ~src:Scalars ~dst:metric c.index c.scalar
    | Point (metric, p) ->
        match metric with
        | Base.Bytes -> Base.advance p.bytes p.part
        | Base.Units -> Base.advance p.units p.part
        | Base.Scalars -> Ok p.scalar

  let unit_at : (utf16, utf16) cursor -> int option = function
    | Cluster _ -> assert false
    | Point (_, p) ->
        if host p = Storage.length p.text then None
        else Some (Codecs.Utf16.unit_at (Storage.get p.text (host p)) p.part)

  let next : type s u. (s, u) cursor -> (s, u) cursor option = function
    | Cluster (metric, c) ->
        if c.completed = Array.length c.ends then None
        else Some (Cluster (metric, { c with scalar = c.ends.(c.completed); completed = c.completed + 1 }))
    | Point (metric, p) ->
        if host p = Storage.length p.text then None
        else
          let cp = Storage.get p.text (host p) in
          let p = if p.part + 1 = width metric cp then advance p cp
            else { p with part = p.part + 1 } in
          Some (Point (metric, p))

  let boundary_at c n = if n = 0 then 0 else c.ends.(n - 1)

  let previous : type s u. (s, u) cursor -> (s, u) cursor option = function
    | Cluster (metric, c) ->
        if c.scalar = 0 then None
        else
          let completed =
            if boundary_at c c.completed = c.scalar then c.completed - 1 else c.completed
          in
          Some (Cluster (metric, { c with scalar = boundary_at c completed; completed }))
    | Point (metric, p) ->
        if p.part > 0 then Some (Point (metric, { p with part = p.part - 1 }))
        else if host p = 0 then None
        else
          let cp = Storage.get p.text (Storage.previous p.text (host p)) in
          Some (Point (metric,
            { text = p.text; bytes = p.bytes - width Bytes cp;
              units = p.units - width Units cp; scalar = p.scalar - 1;
              part = width metric cp - 1 }))
end

type column

let grapheme_length = nonnegative
let column_length = nonnegative

let cluster_columns text start stop =
  let rec loop i columns =
    if i = stop then columns
    else
      let cp = Storage.get text i in
      let next = i + host_width cp in
      match Data.cell_width cp with
      | Wide -> 2
      | Emoji_variant when next < stop && Storage.get text next = 0xfe0f -> 2
      | Narrow | Emoji_variant -> loop next 1
      | Zero -> loop next columns
  in
  loop start 0

let truncate ?(preserve_graphemes = false) ?max_bytes ?max_units ?max_scalars
    ?max_graphemes ?max_columns text =
  let limit = scalar_prefix ?max_bytes ?max_units ?max_scalars text in
  let prefix n = if n = Storage.length text then text else Storage.sub text 0 n in
  match max_graphemes, max_columns with
  | None, None when not preserve_graphemes -> prefix limit
  | _ ->
      let remaining = ref (Option.value ~default:max_int max_graphemes) in
      let columns = ref (Option.value ~default:0 max_columns) in
      let exception Cut of int in
      let visit span =
        if span.stop > limit || !remaining = 0 then raise (Cut span.start);
        decr remaining;
        if Option.is_some max_columns then (
          let cost = cluster_columns text span.start span.stop in
          if cost > !columns then raise (Cut span.start);
          columns := !columns - cost)
      in
      try
        (if Storage.utf8 then Grapheme.iter Bytes visit text
         else Grapheme.iter Units visit text);
        text
      with Cut n -> prefix n
