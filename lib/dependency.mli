(** Check value types, module dependencies, [@last] references, and initialization.
    Each module is paired with its source filename for diagnostics. *)
val check : (string * Ast.module_) list -> (unit, Diagnostic.t) result
