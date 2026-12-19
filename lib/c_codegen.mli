type output = Program | Skeleton

(** Generate C99 for a checked program with the selected root module. *)
val generate :
  output -> root:string -> (string * Ast.module_) list ->
  (string, Diagnostic.t) result
