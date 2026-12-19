open Ast

module Names = Map.Make (String)
module Input_names = Set.Make (String)
module Ids = Set.Make (Int)

type output = Program | Skeleton
type value = Input of port | Slot of int * string
type rule = {
  id : int;
  timing : int;
  expression : string;
  current : Ids.t;
  previous : Ids.t;
}

type scope = {
  instance : int;
  active : string;
  clock : string;
  nodes : (int * rule list) list;
  switches : rule list;
}

type forward = { src : int; dst : int; name : int }
type instance = {
  id : int;
  path : string;
  global_children : int list;
  states : (int * int list) list;
  initial_state : int option;
}

type generation = {
  modules : (string * module_) Names.t;
  layouts : Buffer.t;
  literals : Buffer.t;
  timings : Buffer.t;
  timing_ids : (Schedule.t, int) Hashtbl.t;
  first_reads : (string, int) Hashtbl.t;
  mutable next_instance : int;
  mutable next_slot : int;
  mutable next_rule : int;
  mutable slots : (int * string) list;
  mutable scopes : scope list;
  mutable forwards : forward list;
  mutable instances : instance list;
}

let line b fmt = Printf.ksprintf (fun s -> Buffer.add_string b s; Buffer.add_char b '\n') fmt
let c_type = function "Bool" -> "bool" | _ -> "int"
let get_slot = function Slot (id, path) -> id, path | Input _ -> assert false
let read_name (port : port) = "tstorm_read_" ^ port.name
let write_name (port : port) = "tstorm_write_" ^ port.name
let fail filename span message = raise (Diagnostic.Error { filename; span; message })

let split items =
  List.fold_right (fun item (decls, states) ->
    match item with
    | Declaration d -> d :: decls, states
    | State s -> decls, s :: states) items ([], [])

let normalize digits =
  let rec start i =
    if i + 1 < String.length digits && digits.[i] = '0' then start (i + 1) else i
  in
  let i = start 0 in
  String.sub digits i (String.length digits - i)

let literal gen ~error span negative digits =
  let digits = normalize digits in
  let largest = "18446744073709551615" in
  if String.length digits > String.length largest ||
     (String.length digits = String.length largest && digits > largest) then
    error span "integer literal is too large for C code generation";
  let value = "UINT64_C(" ^ digits ^ ")" in
  if digits = "0" then "0"
  else if negative then (
    line gen.literals "#if %s - 1 > -(INT_MIN + 1)" value;
    line gen.literals "#error \"TStorm integer literal -%s is outside the range of int\"" digits;
    line gen.literals "#endif";
    "(-(int)(" ^ value ^ " - 1) - 1)"
  ) else (
    line gen.literals "#if %s > INT_MAX" value;
    line gen.literals "#error \"TStorm integer literal %s is outside the range of int\"" digits;
    line gen.literals "#endif";
    "((int)" ^ value ^ ")"
  )

let rec timing_id gen schedule =
  match Hashtbl.find_opt gen.timing_ids schedule with
  | Some id -> id
  | None ->
      let binary kind a b =
        let left = timing_id gen a in
        let right = timing_id gen b in
        kind, 0, 0, left, right
      in
      let kind, offset, period, left, right = match schedule with
        | Schedule.Never -> "EMPTY", 0, 0, 0, 0
        | At time -> "ONCE", time, 0, 0, 0
        | Every (period, offset) -> "PERIODIC", offset, period, 0, 0
        | Union (a, b) -> binary "UNION" a b
        | Intersection (a, b) -> binary "INTERSECTION" a b
        | Difference (a, b) -> binary "DIFFERENCE" a b
      in
      let prefix, cycle = Schedule.bounds schedule in
      let id = Hashtbl.length gen.timing_ids in
      Hashtbl.add gen.timing_ids schedule id;
      line gen.timings "    [%d] = {%s, UINT64_C(%d), UINT64_C(%d), %d, %d, UINT64_C(%d), UINT64_C(%d)},"
        id kind offset period left right prefix cycle;
      id

let expression gen ~error env ?states expr =
  let current = ref Ids.empty and previous = ref Ids.empty in
  let inputs = ref Input_names.empty in
  let rec render state_result (expr : expr) =
    let value name =
      match Names.find name env with
      | Input port ->
          inputs := Input_names.add port.name !inputs;
          "sample_" ^ port.name ^ "()"
      | Slot (id, path) ->
          current := Ids.add id !current;
          path
    in
    match expr.value with
    | Integer digits -> literal gen ~error expr.span false digits
    | Boolean flag -> string_of_bool flag
    | Retain -> "-1"
    | Variable name when state_result ->
        string_of_int (Names.find name (Option.get states))
    | Variable name -> value name
    | Last name ->
        let id, _ = get_slot (Names.find name env) in
        previous := Ids.add id !previous;
        Printf.sprintf "previous[%d]" id
    | Unary ("-", {value = Integer digits; _}) -> literal gen ~error expr.span true digits
    | Unary (op, arg) ->
        Printf.sprintf "(%s%s)" (if op = "not" then "!" else op) (render false arg)
    | Binary (op, a, b) ->
        let a = render false a in
        let b = render false b in
        Printf.sprintf "(%s %s %s)" a op b
    | If ({value = Boolean flag; _}, yes, no) ->
        render state_result (if flag then yes else no)
    | If (cond, yes, no) ->
        let cond = render false cond in
        let yes = render state_result yes in
        let no = render state_result no in
        Printf.sprintf "(%s ? %s : %s)" cond yes no
  in
  let result = render (Option.is_some states) expr in
  result, !current, !previous, !inputs

let bind gen path fields types =
  Names.fold (fun name typ env ->
    let field = "value_" ^ name in
    let id = gen.next_slot in
    gen.next_slot <- id + 1;
    let value = path ^ "." ^ field in
    gen.slots <- (id, value) :: gen.slots;
    line fields "    %s %s;" (c_type typ) field;
    Names.add name (Slot (id, value)) env) types Names.empty

let declarations gen decls =
  List.fold_left (fun types (decl : declaration) ->
    match decl.value with
    | Node {name; typ; _} -> Names.add name typ types
    | Newnode {outputs; module_name; _} ->
        let _, child = Names.find module_name gen.modules in
        List.fold_left2 (fun types name (port : port) ->
          Names.add name port.typ types) types outputs child.outputs) Names.empty decls

let emit_rules gen ~error env ?states updates =
  let _, rules = List.fold_left (fun (earlier, rules) (update : update) ->
    let schedule = Schedule.of_ast ~error update.timing in
    let effective = Schedule.difference schedule earlier in
    let rules = match Schedule.first effective with
    | None -> rules
    | Some first ->
      let id = gen.next_rule in
      gen.next_rule <- id + 1;
      let timing = timing_id gen effective in
      let expression, current, previous, inputs = expression gen ~error env ?states update.expression in
      (* All instance and state starts occur at nonnegative module time, so
         the least local firing time is a lower bound on the first request. *)
      Input_names.iter (fun name ->
        let previous = Option.value ~default:first (Hashtbl.find_opt gen.first_reads name) in
        Hashtbl.replace gen.first_reads name (min previous first)) inputs;
      { id; timing; expression; current; previous } :: rules
    in
    Schedule.union earlier schedule, rules) (Schedule.Never, []) updates in
  List.rev rules

let emit_dependencies b name deps =
  if Ids.is_empty deps then "NULL", 0 else (
    line b "static const size_t dependencies_%d[] = {%s};" name
      (String.concat ", " (List.map string_of_int (Ids.elements deps)));
    Printf.sprintf "dependencies_%d" name, Ids.cardinal deps
  )

let rec instantiate gen (filename, (m : module_)) ~path ~active ~inputs =
  let id = gen.next_instance in
  gen.next_instance <- id + 1;
  let error = fail filename in
  let decls, states = split m.items in
  let state_ids = List.mapi (fun i (state : state) -> state.name, i) states
      |> List.to_seq |> Names.of_seq in
  let fields = Buffer.create 128 in
  let persistent = List.fold_left (fun types (port : port) ->
    Names.add port.name port.typ types) (declarations gen decls) m.outputs in
  let persistent = List.fold_left (fun types (state : state) ->
    List.fold_left (fun types (decl : declaration) -> match decl.value with
      | Node {shared = true; name; typ; _} -> Names.add name typ types
      | _ -> types) types state.declarations) persistent states in
  let env = bind gen path fields persistent in
  let env = Names.union (fun _ a _ -> Some a) env inputs in
  let add_scope decls env fields scope_path clock active switches =
    let children, nodes = List.fold_left (fun (children, nodes) (decl : declaration) ->
      match decl.value with
      | Node {name; updates; _} ->
          let slot, _ = get_slot (Names.find name env) in
          let rules = emit_rules gen ~error env updates in
          children, (slot, rules) :: nodes
      | Newnode {outputs; module_name; inputs} ->
          let child_decl = Names.find module_name gen.modules in
          let _, child = child_decl in
          let field = Printf.sprintf "child_%d" gen.next_instance in
          let actuals = List.fold_left2 (fun actuals (formal : port) actual ->
            Names.add formal.name (Names.find actual env) actuals)
            Names.empty child.inputs inputs in
          let child_id, child_env =
            instantiate gen child_decl ~path:(scope_path ^ "." ^ field) ~active ~inputs:actuals in
          line fields "    struct instance_%d %s;" child_id field;
          List.iter2 (fun output (formal : port) ->
            let dst, _ = get_slot (Names.find output env) in
            let src, _ = get_slot (Names.find formal.name child_env) in
            let name = gen.next_rule in
            gen.next_rule <- name + 1;
            gen.forwards <- {src; dst; name} :: gen.forwards) outputs child.outputs;
          child_id :: children, nodes
    ) ([], []) decls in
    gen.scopes <- {instance = id; active; clock; nodes = List.rev nodes; switches} :: gen.scopes;
    List.rev children
  in
  let global_children = add_scope decls env fields path (path ^ ".started") active [] in
  let local_layouts = Buffer.create 128 in
  let states = List.mapi (fun i (state : state) ->
    let field = Printf.sprintf "state_%d" i in
    let scope_path = path ^ ".local." ^ field in
    let active = Printf.sprintf "(%s && %s.state == %d)" active path i in
    let local = Buffer.create 128 in
    let types = declarations gen state.declarations |> Names.filter (fun name _ -> not (Names.mem name env)) in
    let local_env = bind gen scope_path local types in
    let env = Names.union (fun _ a _ -> Some a) local_env env in
    let switches = emit_rules gen ~error env ~states:state_ids state.switches in
    let children = add_scope state.declarations env local scope_path (path ^ ".entered") active switches in
    line local_layouts "        struct {";
    if Buffer.length local = 0 then line local_layouts "            char unused;"
    else String.split_on_char '\n' (Buffer.contents local)
         |> List.iter (fun field -> if field <> "" then line local_layouts "        %s" field);
    line local_layouts "        } %s;" field;
    i, children) states in
  line gen.layouts "struct instance_%d {" id;
  line gen.layouts "    uint64_t started;";
  if states <> [] then (
    line gen.layouts "    uint64_t entered;";
    line gen.layouts "    int state;";
    line gen.layouts "    union {";
    Buffer.add_buffer gen.layouts local_layouts;
    line gen.layouts "    } local;"
  );
  Buffer.add_buffer gen.layouts fields;
  line gen.layouts "};";
  let initial_state = Option.map (fun name -> Names.find name state_ids) m.initial_state in
  gen.instances <- {id; path; global_children; states; initial_state} :: gen.instances;
  id, env

let preamble b =
  Buffer.add_string b
    "/* Generated by TStorm. */\n#include <stdbool.h>\n#include <stdint.h>\n"

let callbacks b (root : module_) =
  line b "extern void tstorm_wait_ms(uint64_t duration_ms);";
  List.iter (fun (port : port) ->
    line b "extern %s %s(void);" (c_type port.typ) (read_name port)) root.inputs;
  List.iter (fun (port : port) ->
    line b "extern void %s(%s value);" (write_name port) (c_type port.typ)) root.outputs

let skeleton gen (root : module_) =
  let b = Buffer.create 256 in
  preamble b;
  line b "extern void tstorm_run(void);";
  line b "";
  line b "void tstorm_wait_ms(uint64_t duration_ms)";
  line b "{";
  line b "    /* Implement a wait for duration_ms on the target. */";
  line b "    (void)duration_ms;";
  line b "}";
  List.iter (fun (port : port) ->
    line b "";
    line b "/* The input must be available from %sms on the module clock." port.available_from_ms;
    (match Hashtbl.find_opt gen.first_reads port.name with
     | None -> line b " * No update in this program reads this input. */"
     | Some time -> line b " * First possible request: no earlier than %dms. */"
         (max time (int_of_string port.available_from_ms)));
    line b "%s %s(void)" (c_type port.typ) (read_name port);
    line b "{";
    line b "    /* Supply the external input value. */";
    line b "    return %s;" (if port.typ = "Bool" then "false" else "0");
    line b "}") root.inputs;
  List.iter (fun (port : port) ->
    line b "";
    line b "void %s(%s value)" (write_name port) (c_type port.typ);
    line b "{";
    line b "    /* Publish the updated value. */";
    line b "    (void)value;";
    line b "}") root.outputs;
  line b "";
  line b "int main(void)";
  line b "{";
  line b "    tstorm_run();";
  line b "    return 0;";
  line b "}";
  Buffer.contents b

let emit_initializers b instances =
  List.iter (fun inst ->
    (match inst.initial_state with
     | None -> ()
     | Some _ ->
         line b "static void enter_%d(int state)" inst.id;
         line b "{";
         line b "    %s.state = state;" inst.path;
         line b "    %s.entered = now;" inst.path;
         line b "    switch (state) {";
         List.iter (fun (i, children) ->
           line b "    case %d:" i;
           List.iter (fun child -> line b "        start_%d();" child) children;
           line b "        break;") inst.states;
         line b "    }";
         line b "}");
    line b "static void start_%d(void)" inst.id;
    line b "{";
    line b "    %s.started = now;" inst.path;
    List.iter (fun id -> line b "    start_%d();" id) inst.global_children;
    Option.iter (fun state -> line b "    enter_%d(%d);" inst.id state) inst.initial_state;
    line b "}";
    line b "") instances

let prepare modules root_decl =
  let _, root = root_decl in
  let gen = {
    modules; layouts = Buffer.create 512; literals = Buffer.create 128; timings = Buffer.create 512;
    timing_ids = Hashtbl.create 16; first_reads = Hashtbl.create 8;
    next_instance = 0; next_slot = 0; next_rule = 0;
    slots = []; scopes = []; forwards = []; instances = [];
  } in
  let empty = timing_id gen Schedule.Never in
  let inputs = List.fold_left (fun env (port : port) ->
    Names.add port.name (Input port) env) Names.empty root.inputs in
  let _, outputs = instantiate gen root_decl ~path:"root" ~active:"true" ~inputs in
  gen, empty, outputs

let program gen empty outputs (root : module_) =
  let b = Buffer.create 8192 in
  let used_inputs = List.filter (fun (port : port) -> Hashtbl.mem gen.first_reads port.name)
      root.inputs in
  let instances = List.rev gen.instances and forwards = List.rev gen.forwards in
  let scopes = List.rev gen.scopes in
  let slot_paths = Array.make gen.next_slot "" in
  List.iter (fun (id, path) -> slot_paths.(id) <- path) gen.slots;
  let switch_rules = List.concat_map (fun scope -> scope.switches) scopes in
  let rules scope = List.concat_map snd scope.nodes @ scope.switches in
  let snapshots = List.fold_left (fun set scope -> List.fold_left (fun set rule ->
    Ids.union set rule.previous) set (rules scope)) Ids.empty scopes in
  preamble b;
  Buffer.add_string b "#include <limits.h>\n#include <stddef.h>\n#include <stdlib.h>\n";
  Buffer.add_buffer b gen.literals;
  callbacks b root;
  Buffer.add_string b C_runtime.schedules;
  line b "static const struct timing timings[] = {";
  Buffer.add_buffer b gen.timings;
  line b "};";
  Buffer.add_string b C_runtime.scheduler;
  Buffer.add_buffer b gen.layouts;
  line b "static struct instance_0 root;";
  line b "static uint64_t now;";
  line b "static bool started;";
  if not (Ids.is_empty snapshots) then line b "static int previous[%d];" gen.next_slot;
  List.iter (fun (port : port) ->
    line b "static bool sampled_%s;" port.name;
    line b "static %s cached_%s;" (c_type port.typ) port.name;
    line b "static inline %s sample_%s(void)" (c_type port.typ) port.name;
    line b "{";
    line b "    if (!sampled_%s) {" port.name;
    line b "        cached_%s = %s();" port.name (read_name port);
    line b "        sampled_%s = true;" port.name;
    line b "    }";
    line b "    return cached_%s;" port.name;
    line b "}") used_inputs;
  emit_initializers b instances;
  let emit_task id dst body =
    line b "static void update_%d(void)" id;
    line b "{";
    line b "    %s = %s;" slot_paths.(dst) body;
    line b "}"
  in
  let task id deps =
    let pointer, count = emit_dependencies b id deps in
    Printf.sprintf "(struct task){update_%d, %s, %d}" id pointer count
  in
  let assignments = Hashtbl.create gen.next_rule in
  List.iter (fun scope ->
    List.iter (fun (dst, rules) -> List.iter (fun (rule : rule) ->
      emit_task rule.id dst rule.expression;
      Hashtbl.add assignments rule.id (task rule.id rule.current)) rules) scope.nodes) scopes;
  List.iter (fun {src; dst; name} ->
    emit_task name dst slot_paths.(src);
    Hashtbl.add assignments name (task name (Ids.singleton src))) forwards;
  List.iter (fun (rule : rule) ->
    line b "static int choose_%d(void)" rule.id;
    line b "{";
    line b "    return %s;" rule.expression;
    line b "}") switch_rules;
  line b "";
  line b "bool tstorm_step(void)";
  line b "{";
  line b "    if (!started) {";
  line b "        start_0();";
  line b "        started = true;";
  line b "    }";
  line b "    uint64_t next = next_after(%d, 0, now);" empty;
  List.iter (fun scope -> match rules scope with
    | [] -> ()
    | rules ->
        line b "    if (%s) {" scope.active;
        List.iter (fun rule ->
          line b "        next = min_time(next, next_after(%d, %s, now));" rule.timing scope.clock)
          rules;
        line b "    }") scopes;
  line b "    if (next == NEVER) return false;";
  line b "    tstorm_wait_ms(next - now);";
  line b "    now = next;";
  List.iter (fun (port : port) -> line b "    sampled_%s = false;" port.name) used_inputs;
  let slot_count = max 1 gen.next_slot in
  line b "    struct task tasks[%d] = {{0}};" slot_count;
  if not (Ids.is_empty snapshots) then line b "    bool snapshot[%d] = {false};" slot_count;
  if switch_rules <> [] then
    line b "    int (*switches[%d])(void) = {NULL};" gen.next_instance;
  let select scope rules emit =
    List.iteri (fun i rule ->
      line b "        %s (contains(%d, now - %s)) {" (if i = 0 then "if" else "else if")
        rule.timing scope.clock;
      emit rule;
      Ids.iter (fun id -> line b "            snapshot[%d] = true;" id) rule.previous;
      line b "        }") rules
  in
  List.iter (fun scope -> if rules scope <> [] then (
    line b "    if (%s) {" scope.active;
    List.iter (fun (dst, rules) -> select scope rules (fun rule ->
      line b "            tasks[%d] = %s;" dst (Hashtbl.find assignments rule.id))) scope.nodes;
    select scope scope.switches (fun rule ->
      line b "            switches[%d] = choose_%d;" scope.instance rule.id);
    line b "    }"
  )) scopes;
  List.iter (fun {src; dst; name} ->
    line b "    if (tasks[%d].run) tasks[%d] = %s;" src dst (Hashtbl.find assignments name)) forwards;
  Ids.iter (fun id -> line b "    if (snapshot[%d]) previous[%d] = %s;" id id slot_paths.(id)) snapshots;
  List.iter (fun (port : port) ->
    let id, _ = get_slot (Names.find port.name outputs) in
    line b "    bool updated_%s = tasks[%d].run != NULL;" port.name id) root.outputs;
  line b "    run_updates(tasks, %d);" slot_count;
  List.iter (fun (port : port) ->
    let _, path = get_slot (Names.find port.name outputs) in
    line b "    if (updated_%s) %s(%s);" port.name (write_name port) path) root.outputs;
  if switch_rules <> [] then (
    List.iter (fun inst -> if inst.states <> [] then
      line b "    int target_%d = switches[%d] ? switches[%d]() : -1;" inst.id inst.id inst.id) instances;
    (* Evaluate all switches before resetting any state-owned module. *)
    List.iter (fun inst -> if inst.states <> [] then
      line b "    if (target_%d >= 0) enter_%d(target_%d);" inst.id inst.id inst.id) instances
  );
  line b "    return true;";
  line b "}";
  line b "";
  line b "void tstorm_run(void)";
  line b "{";
  line b "    while (tstorm_step()) {}";
  line b "}";
  Buffer.contents b

let generate output ~root sources =
  match Dependency.check sources with
  | Error _ as error -> error
  | Ok () ->
      let modules = List.fold_left (fun env (filename, (m : module_)) ->
        Names.add m.name (filename, m) env) Names.empty sources in
      let position : position = {offset = 0; line = 1; column = 1} in
      try
        match Names.find_opt root modules with
        | None -> fail "<command line>" {start = position; stop = position} ("unknown root module: " ^ root)
        | Some ((filename, m) as root_decl) ->
            (try
               let gen, empty, outputs = prepare modules root_decl in
               Ok (match output with Program -> program gen empty outputs m | Skeleton -> skeleton gen m)
             with Schedule.Limit ->
               fail filename m.span "timing expressions exceeded the range for C code generation")
      with Diagnostic.Error error -> Error error
