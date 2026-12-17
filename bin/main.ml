let read_all channel =
  let buffer = Buffer.create 4096 in
  (try while true do Buffer.add_channel buffer channel 4096 done with End_of_file -> ());
  Buffer.contents buffer

let () =
  let files = ref [] in
  let syntax_only = ref false in
  Arg.parse [ "-", Arg.Unit (fun () -> files := "-" :: !files), "Read standard input";
              "--syntax-only", Arg.Set syntax_only, "Skip dependency analysis" ]
    (fun file -> files := file :: !files)
    "TStorm checker (milliseconds only)\nUsage: main.exe FILE.tstorm ...\nUse - for standard input.";
  if !files = [] then (prerr_endline "expected a source file (or - for stdin)"; exit 2);
  let failed = ref false in
  let report error =
    failed := true;
    prerr_endline (Tstorm.Diagnostic.to_string error)
  in
  let parsed = List.filter_map (fun filename ->
    try
      let source = if filename = "-" then read_all stdin else
        let channel = open_in_bin filename in
        Fun.protect ~finally:(fun () -> close_in channel) (fun () -> read_all channel)
      in
      match Tstorm.Parser.parse_string ~filename source with
      | Ok modules -> Some (filename, modules)
      | Error error -> report error; None
    with Sys_error message -> failed := true; prerr_endline message; None
  ) (List.rev !files)
  in
  if not !failed && not !syntax_only then (
    let sources = List.concat_map (fun (filename, modules) ->
      List.map (fun m -> (filename, m)) modules) parsed in
    match Tstorm.Dependency.check sources with Ok () -> () | Error error -> report error
  );
  if not !failed || !syntax_only then
    List.iter (fun (filename, modules) ->
      Printf.printf "%s: OK (%d module(s))\n" filename (List.length modules)) parsed;
  if !failed then exit 1
