open Ast
open Lexer

type cursor = { tokens : token array; mutable index : int; filename : string }
let current p = p.tokens.(p.index)
let previous p = p.tokens.(max 0 (p.index - 1))
let text = function Word s | Symbol s | Number s -> s | Eof -> "end of file"
let at p s = match (current p).kind with
  | Word word | Symbol word -> word = s
  | _ -> false
let bump p = let t = current p in if t.kind <> Eof then p.index <- p.index + 1; t
let fail p message =
  raise (Diagnostic.Error { filename = p.filename; span = (current p).span; message })
let accept p s = if at p s then (ignore (bump p); true) else false
let expect p s =
  if not (accept p s) then
    fail p (Printf.sprintf "expected %S, found %S" s (text (current p).kind))
let identifier p = match (current p).kind with
  | Word s when not (List.mem s reserved) -> ignore (bump p); s
  | _ -> fail p "expected an identifier"
let span_from p start = { start; stop = (previous p).span.stop }
let located p start value = { value; span = span_from p start }

let milliseconds p =
  let number = match (current p).kind with
    | Number s -> ignore (bump p); s
    | _ -> fail p "expected a nonnegative integer time in milliseconds"
  in
  if not (accept p "ms") then fail p "only the time unit ms is supported";
  number

(* Precedence, from low to high: or; and / but not; atomic timings. *)
let rec timing p = timing_or p
and timing_or p =
  let first = timing_and p in
  let rec loop (left : timing) =
    if accept p "or" then
      let right = timing_and p in
      loop (located p left.span.start (Union (left, right)))
    else left
  in loop first
and timing_and p =
  let first = timing_atom p in
  let rec loop (left : timing) =
    if accept p "and" then
      let right = timing_atom p in
      loop (located p left.span.start (Intersection (left, right)))
    else if accept p "but" then (
      expect p "not"; expect p "(";
      let right = timing p in expect p ")";
      loop (located p left.span.start (Difference (left, right))))
    else left
  in loop first
and timing_atom p =
  let start = (current p).span.start in
  if accept p "(" then (
    let t = timing p in expect p ")"; located p start t.value)
  else
    let period_ms = milliseconds p in
    if accept p "*" then (
      expect p "@n"; expect p "+";
      let offset_ms = milliseconds p in
      located p start (Periodic { period_ms; offset_ms }))
    else located p start (Once period_ms)

let precedence = function
  | "||" -> 1 | "&&" -> 2
  | "==" | "!=" | "<" | "<=" | ">" | ">=" -> 3
  | "+" | "-" -> 4 | "*" | "/" | "%" -> 5 | _ -> 0

let rec expression p = binary p 1
and binary p minimum =
  let first = prefix p in
  let rec loop (left : expr) =
    let op = text (current p).kind in
    let priority = precedence op in
    if priority < minimum then left
    else (
      ignore (bump p);
      let right = binary p (priority + 1) in
      loop (located p left.span.start (Binary (op, left, right))))
  in loop first
and prefix p =
  let start = (current p).span.start in
  if accept p "if" then (
    let condition = expression p in expect p "then";
    let yes = expression p in expect p "else";
    let no = expression p in located p start (If (condition, yes, no)))
  else if at p "-" || at p "!" || at p "not" then (
    let op = text (bump p).kind in
    let operand = prefix p in located p start (Unary (op, operand)))
  else if accept p "(" then (
    let e = expression p in expect p ")"; located p start e.value)
  else if accept p "@retain" then located p start Retain
  else if accept p "True" then located p start (Boolean true)
  else if accept p "False" then located p start (Boolean false)
  else match (current p).kind with
    | Number s -> ignore (bump p); located p start (Integer s)
    | Word s when not (List.mem s reserved) ->
        ignore (bump p);
        let value = if accept p "@last" then Last s else Variable s in
        located p start value
    | _ -> fail p "expected an expression"

let updates p =
  expect p "{";
  if at p "}" then fail p "expected at least one update rule";
  let rec loop acc =
    let start = (current p).span.start in
    let timing = timing p in expect p "=>";
    let expression = expression p in
    ignore (accept p ";");
    let rule = { timing; expression; span = span_from p start } in
    if accept p "}" then List.rev (rule :: acc)
    else loop (rule :: acc)
  in loop []

let identifiers p =
  expect p "(";
  if accept p ")" then []
  else
    let rec loop acc =
      let name = identifier p in
      if accept p "," then loop (name :: acc)
      else (expect p ")"; List.rev (name :: acc))
    in loop []

let declaration p =
  let start = (current p).span.start in
  if accept p "newnode" then (
    let outputs = identifiers p in expect p "=";
    let module_name = identifier p in
    let inputs = identifiers p in
    located p start (Newnode { outputs; module_name; inputs }))
  else (
    let shared = accept p "shared" in expect p "node";
    let name = identifier p in expect p ":";
    let typ = identifier p in expect p "=";
    let updates = updates p in
    located p start (Node { shared; name; typ; updates }))

let is_declaration p = at p "node" || at p "shared" || at p "newnode"
let state p =
  let start = (current p).span.start in expect p "state";
  let name = identifier p in expect p "{";
  let rec declarations acc =
    if is_declaration p then
      let d = declaration p in declarations (d :: acc)
    else List.rev acc
  in
  let declarations = declarations [] in
  expect p "switch"; expect p ":";
  let switches = updates p in expect p "}";
  { name; declarations; switches; span = span_from p start }

let ports ~allow_timing p =
  let rec loop acc = match (current p).kind with
    | Word s when not (List.mem s reserved) ->
        let start = (current p).span.start in
        let name = identifier p in
        if not allow_timing && at p "{" then
          fail p "input declarations cannot specify timing; use a node update rule";
        let timing = if accept p "{" then (
          let t = timing p in expect p "}"; Some t) else None in
        expect p ":";
        let typ = identifier p in
        let port = { name; typ; timing; span = span_from p start } in
        loop (port :: acc)
    | _ -> List.rev acc
  in loop []

let module_ p =
  let start = (current p).span.start in expect p "module";
  let name = identifier p in expect p "in";
  let inputs = ports ~allow_timing:false p in expect p "out";
  let outputs = ports ~allow_timing:true p in
  let initial_state = if accept p "init" then (
    let start = (previous p).span.start in
    let state_name = identifier p in
    Some (state_name, span_from p start)) else None in
  let rec items acc =
    if is_declaration p then
      let d = declaration p in items (Declaration d :: acc)
    else if at p "state" then
      let s = state p in items (State s :: acc)
    else List.rev acc
  in
  let items = items [] in
  let states = List.filter_map (function State s -> Some s | Declaration _ -> None) items in
  let invalid span message =
    raise (Diagnostic.Error { filename = p.filename; span; message })
  in
  (match states, initial_state with
   | [], None -> ()
   | [], Some (_, span) ->
       invalid span "init is not allowed in a module without state modules"
   | first :: _, None ->
       invalid first.span "init is required in a module containing state modules"
   | _, Some (state_name, span) ->
       if not (List.exists (fun (s : state) -> s.name = state_name) states) then
         invalid span (Printf.sprintf "initial state module %S is not defined in module %S" state_name name));
  let initial_state = Option.map fst initial_state in
  { name; inputs; outputs; initial_state; items; span = span_from p start }

let parse_string ?(filename = "<string>") source =
  try
    let p = { tokens = tokenize ~filename source; index = 0; filename } in
    if (current p).kind = Eof then fail p "expected a module";
    let rec modules acc =
      if (current p).kind = Eof then List.rev acc
      else let m = module_ p in modules (m :: acc)
    in
    Ok (modules [])
  with Diagnostic.Error error -> Error error
