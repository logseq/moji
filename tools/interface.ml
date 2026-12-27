let () =
  let marker = "(* " ^ Sys.argv.(1) ^ " string adapters *)" in
  let lines = In_channel.with_open_text Sys.argv.(3) In_channel.input_lines in
  let matches line = String.trim line = marker in
  if List.length (List.filter matches lines) <> 1 then failwith ("Expected one " ^ marker);
  List.iter (fun line ->
    if matches line then
      print_endline (In_channel.with_open_bin Sys.argv.(2) In_channel.input_all)
    else print_endline line) lines
