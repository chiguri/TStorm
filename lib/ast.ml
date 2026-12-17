type position = { offset : int; line : int; column : int }
type span = { start : position; stop : position }
type 'a located = { value : 'a; span : span }

type timing = timing_desc located
and timing_desc =
  | Once of string
  | Periodic of { period_ms : string; offset_ms : string }
  | Union of timing * timing
  | Intersection of timing * timing
  | Difference of timing * timing

type expr = expr_desc located
and expr_desc =
  | Integer of string
  | Boolean of bool
  | Variable of string
  | Last of string
  | Retain
  | Unary of string * expr
  | Binary of string * expr * expr
  | If of expr * expr * expr

type port = { name : string; typ : string; available_from_ms : string; span : span }
type update = { timing : timing; expression : expr; span : span }
type declaration = declaration_desc located
and declaration_desc =
  | Node of { shared : bool; name : string; typ : string; updates : update list }
  | Newnode of { outputs : string list; module_name : string; inputs : string list }

type state = {
  name : string;
  declarations : declaration list;
  switches : update list;
  span : span;
}
type item = Declaration of declaration | State of state
type module_ = {
  name : string;
  inputs : port list;
  outputs : port list;
  initial_state : string option;
  items : item list;
  span : span;
}
type program = module_ list
