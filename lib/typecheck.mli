type t = Int | Bool

val of_name : error:(Ast.span -> string -> unit) -> Ast.span -> string -> t

val expect :
  error:(Ast.span -> string -> unit) ->
  Ast.span -> context:string -> expected:t -> t -> unit

val value :
  error:(Ast.span -> string -> unit) ->
  lookup:(string -> Ast.span -> t) -> context:string -> expected:t -> Ast.expr -> unit

val switch :
  error:(Ast.span -> string -> unit) ->
  lookup:(string -> Ast.span -> t) -> is_state:(string -> bool) -> Ast.expr -> unit
