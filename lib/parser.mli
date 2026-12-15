(** Parse a nonempty sequence of TStorm modules. Times must use integer ms.
    Syntax failures are returned with their source location. Modules containing
    states must specify an init naming a state in the same module; modules
    without states must omit init. Other semantic checks (including general
    name resolution or type checking) are not performed. *)
val parse_string :
  ?filename:string -> string -> (Ast.program, Diagnostic.t) result
