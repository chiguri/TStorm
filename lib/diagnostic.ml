type t = { filename : string; span : Ast.span; message : string }
exception Error of t

let to_string error =
  Printf.sprintf "%s:%d:%d: %s" error.filename
    error.span.start.line error.span.start.column error.message
