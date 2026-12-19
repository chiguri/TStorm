let read_all channel =
  let buffer = Buffer.create 4096 in
  (try while true do Buffer.add_channel buffer channel 4096 done with End_of_file -> ());
  Buffer.contents buffer

let () =
  let files = ref [] in
  let syntax_only = ref false in
  let emit_c = ref None and emit_skeleton = ref None in
  Arg.parse [ "-", Arg.Unit (fun () -> files := "-" :: !files), "Read standard input";
              "--syntax-only", Arg.Set syntax_only, "Check syntax only";
              "--emit-c", Arg.String (fun root -> emit_c := Some root),
              "MODULE Generate C for MODULE on standard output";
              "--emit-skeleton", Arg.String (fun root -> emit_skeleton := Some root),
              "MODULE Generate C callbacks for MODULE on standard output" ]
    (fun file -> files := file :: !files)
    "TStorm checker (milliseconds only)\nUsage: main.exe FILE.tstorm ...\nUse - for standard input.";
  if !files = [] then (prerr_endline "expected a source file (or - for stdin)"; exit 2);
  let emission = match !syntax_only, !emit_c, !emit_skeleton with
    | _, None, None -> None
    | false, Some root, None -> Some (Tstorm.C_codegen.Program, root)
    | false, None, Some root -> Some (Tstorm.C_codegen.Skeleton, root)
    | _ -> prerr_endline "choose one of --syntax-only, --emit-c, or --emit-skeleton"; exit 2
  in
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
    match emission with
    | None -> (match Tstorm.Dependency.check sources with Ok () -> () | Error error -> report error)
    | Some (output, root) ->
        (match Tstorm.C_codegen.generate output ~root sources with
         | Ok code -> print_string code
         | Error error -> report error)
  );
  if emission = None && (not !failed || !syntax_only) then
    List.iter (fun (filename, modules) ->
      Printf.printf "%s: OK (%d module(s))\n" filename (List.length modules)) parsed;
  if !failed then exit 1
