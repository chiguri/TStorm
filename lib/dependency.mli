(** Check module and value dependencies, including direct [@last] references.
    Each module is paired with its source filename for diagnostics. *)
val check : (string * Ast.module_) list -> (unit, Diagnostic.t) result
