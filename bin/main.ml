let read_all channel =
  let buffer = Buffer.create 4096 in
  (try while true do Buffer.add_channel buffer channel 4096 done with End_of_file -> ());
  Buffer.contents buffer

let () =
  let files = ref [] in
  Arg.parse [ "-", Arg.Unit (fun () -> files := "-" :: !files), "Read standard input" ]
    (fun file -> files := file :: !files)
    "TStorm syntax checker (milliseconds only)\nUsage: main.exe FILE.tstorm ...\nUse - for standard input.";
  if !files = [] then (prerr_endline "expected a source file (or - for stdin)"; exit 2);
  let failed = ref false in
  List.iter (fun filename ->
    try
      let source = if filename = "-" then read_all stdin else
        let channel = open_in_bin filename in
        Fun.protect ~finally:(fun () -> close_in channel) (fun () -> read_all channel)
      in
      match Tstorm.Parser.parse_string ~filename source with
      | Ok modules -> Printf.printf "%s: OK (%d module(s))\n" filename (List.length modules)
      | Error error -> failed := true; prerr_endline (Tstorm.Diagnostic.to_string error)
    with Sys_error message -> failed := true; prerr_endline message
  ) (List.rev !files);
  if !failed then exit 1
