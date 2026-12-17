open Tstorm
open Ast

let failures = ref 0
let checks = ref 0
let check name condition =
  incr checks;
  if not condition then (incr failures; Printf.eprintf "FAIL: %s\n" name)
let parse source = match Parser.parse_string source with
  | Ok ast -> ast
  | Error e -> failwith (Diagnostic.to_string e)
let module_prefix = "module m in x { 0ms } : Int out y { 1ms } : Int\n"
let node expression = module_prefix ^ "node y : Int = { 1ms => " ^ expression ^ " }"
let expect_error name source =
  check name (match Parser.parse_string source with Error _ -> true | Ok _ -> false)
let expression source =
  match parse (node source) with
  | [{ items = [Declaration { value = Node { updates = [u]; _ }; _ }]; _ }] -> u.expression
  | _ -> failwith "unexpected expression fixture"

let () =
  let e = expression "1 + 2 * 3 - 4" in
  check "arithmetic precedence and left associativity"
    (match e.value with
     | Binary ("-", { value = Binary ("+", _, { value = Binary ("*", _, _); _ }); _ }, _) -> true
     | _ -> false);
  check "boolean precedence"
    (match (expression "x > 1 && x <= 3 || False").value with
     | Binary ("||", { value = Binary ("&&", _, _); _ }, _) -> true | _ -> false);
  check "nested conditionals / dangling else"
    (match (expression "if True then if False then 1 else 2 else -3").value with
     | If (_, { value = If _; _ }, { value = Unary ("-", _); _ }) -> true | _ -> false);
  check "last reference" ((expression "x@last").value = Last "x");
  check "timing precedence"
    (match parse (module_prefix ^
       "shared node y : Int = { 1ms or 2ms and 3ms but not(4ms) => 1; }") with
     | [{ items = [Declaration { value = Node { shared = true; updates = [u]; _ }; _ }]; _ }] ->
         (match u.timing.value with
          | Union (_, { value = Difference ({ value = Intersection _; _ }, _); _ }) -> true
          | _ -> false)
     | _ -> false);
  check "input and output availability times"
    (match parse module_prefix with
     | [{ inputs = [{ available_from_ms = "0"; _ }];
          outputs = [{ available_from_ms = "1"; _ }]; _ }] -> true
     | _ -> false);
  check "parenthesized update timings and empty newnode arguments"
    (List.length (parse (module_prefix ^
       "node y : Int = { (1ms * @n + 0ms) or 2ms => x }\nnewnode () = clock()")) = 1);
  check "periodic input sampling in a node update rule"
    (match parse (module_prefix ^ "node y : Int = { 10ms * @n + 10ms => x }") with
     | [{ items = [Declaration { value = Node { updates = [u]; _ }; _ }]; _ }] ->
         u.timing.value = Periodic { period_ms = "10"; offset_ms = "10" }
         && u.expression.value = Variable "x"
     | _ -> false);
  check "multiple ports and newnode bindings"
    (match parse "module m in a { 0ms } : Int b { 0ms } : Bool out c { 1ms } : Int d { 1ms } : Bool newnode (c,d) = f(a,b)" with
     | [{ inputs = [_; _]; outputs = [_; _];
          items = [Declaration { value = Newnode { outputs = ["c"; "d"]; inputs = ["a"; "b"]; _ }; _ }]; _ }] -> true
     | _ -> false);
  check "multiple modules" (List.length (parse "module a in out module b in out") = 2);
  check "state plus trailing global declaration and comments"
    (List.length (parse (module_prefix ^
      "init idle\nstate idle { newnode (z) = f(x) switch: { 0ms => @retain } }\n" ^
      "# comment\nnode y : Int = { 0ms => z; 1ms => y@last + 1 } # eof")) = 1);
  let idle = "state idle { switch: { 0ms => @retain } }\n" in
  let active = "state active { switch: { 0ms => @retain } }\n" in
  check "init can select a later state"
    (match parse (module_prefix ^ "init active\n" ^ idle ^ active) with
     | [{ initial_state = Some "active"; _ }] -> true | _ -> false);
  check "stateless module omits init"
    (match parse (node "1") with
     | [{ initial_state = None; _ }] -> true | _ -> false);
  check "init validation is local to each module"
    (List.length (parse (module_prefix ^ "init idle\n" ^ idle ^ "module other in out")) = 2);
  let expect_init_error name source line column message =
    check name (match Parser.parse_string ~filename:"init.tstorm" source with
      | Error e -> e.filename = "init.tstorm" && e.span.start.line = line
          && e.span.start.column = column && e.message = message
      | Ok _ -> false)
  in
  expect_init_error "missing init points to first state"
    (module_prefix ^ idle) 2 1
    "init is required in a module containing state modules";
  expect_init_error "stateless init points to init declaration"
    (module_prefix ^ "  init idle\n") 2 3
    "init is not allowed in a module without state modules";
  expect_init_error "undefined initial state points to init declaration"
    (module_prefix ^ "init absent\n" ^ idle) 2 1
    "initial state module \"absent\" is not defined in module \"m\"";
  expect_error "a different module's state cannot satisfy init"
    (module_prefix ^ "init active\n" ^ idle ^
     "module other in out init active\n" ^ active);
  expect_error "a later module's init cannot initialize an earlier module"
    (module_prefix ^ idle ^ "module other in out init active\n" ^ active);
  expect_error "newnode does not count as a state module"
    (module_prefix ^ "init idle\nnewnode (y) = idle(x)");
  expect_error "a node cannot satisfy the initial state reference"
    (module_prefix ^ "init active\nnode active : Int = { 0ms => 1 }\n" ^ idle);
  List.iter (fun (name, source) -> expect_error name source) [
    "empty file", "";
    "missing module name", "module in out";
    "missing in", "module m out";
    "missing output section", "module m in x { 0ms } : Int";
    "missing type", "module m in x { 0ms } out";
    "missing input availability", "module m in x : Int out";
    "missing output availability", "module m in out y : Int";
    "periodic input availability", "module m in x { 10ms * @n + 10ms } : Int out";
    "multiple output availability times", "module m in out y { 10ms or 20ms } : Int";
    "empty node rules", module_prefix ^ "node y : Int = {}";
    "empty switch rules", module_prefix ^ "state idle { switch: {} }";
    "missing switch", module_prefix ^ "state idle {}";
    "missing braces", module_prefix ^ "node y : Int = { 1ms => 1";
    "missing arrow", module_prefix ^ "node y : Int = { 1ms 1 }";
    "missing expression", node "";
    "missing else", node "if True then 1";
    "missing operand", node "1 +";
    "unknown annotation", node "x@oops";
    "bare last", node "@last";
    "invalid symbol", node "1 $ 2";
    "trailing garbage", node "1" ^ " garbage";
    "second time unit", module_prefix ^ "node y : Int = { 1s => 1 }";
    "microsecond time unit", module_prefix ^ "node y : Int = { 1us => 1 }";
    "missing time unit", module_prefix ^ "node y : Int = { 1 => 1 }";
    "fractional time", module_prefix ^ "node y : Int = { 1.5ms => 1 }";
    "negative time", module_prefix ^ "node y : Int = { -1ms => 1 }";
    "missing periodic offset", module_prefix ^ "node y : Int = { 1ms * @n => 1 }";
    "newnode expression input", module_prefix ^ "newnode (y) = f(x + 1)";
    "newnode trailing comma", module_prefix ^ "newnode (y,) = f(x)";
    "old newnode syntax", module_prefix ^ "(y) = newnode(x)";
    "duplicate init syntax", module_prefix ^ "init idle init other";
    "reserved identifier", "module if in out";
    "expression juxtaposition", node "1 2";
    "extra semicolon", node "1;;";
  ];
  check "CRLF diagnostic location"
    (match Parser.parse_string ~filename:"bad.tstorm"
       "module m\r\nin\r\nout\r\nnode y : Int = {\r\n  1s => 0\r\n}" with
     | Error e -> e.filename = "bad.tstorm" && e.span.start.line = 5 && e.span.start.column = 4
     | Ok _ -> false);
  check "AST source span"
    (let e = expression "x@last + 1" in e.span.start.line = 2 && e.span.stop.offset > e.span.start.offset);
  check "large integer preserved without machine overflow"
    ((expression "99999999999999999999999999999999").value = Integer "99999999999999999999999999999999");
  if !failures > 0 then exit 1;
  Printf.printf "All %d parser tests passed.\n" !checks
