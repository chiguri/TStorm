open Ast

module Names = Map.Make (String)
module Name_set = Set.Make (String)

type clock = Module | State
type guard = { clock : clock; schedule : Schedule.t }
type rule = { guard : guard; expression : expr }
type source =
  | Input
  | Held
  | Node of { rules : rule list; guard : guard }
  | Child of string list

type binding = { source : source; typ : Typecheck.t; span : span }
type edge = { target : string; guards : guard list; span : span }
type summary = Name_set.t list

let fail filename span message =
  raise (Diagnostic.Error { filename; span; message })

let first error span schedule =
  try Schedule.first schedule with Schedule.Limit ->
    error span "timing analysis exceeded its range; simplify the timing expressions";
    None

let scheduled error clock updates =
  let _, rules = List.fold_left (fun (earlier, rules) (update : update) ->
    let schedule = Schedule.of_ast ~error update.timing in
    if Schedule.contains schedule 0 then
      error update.timing.span "an update rule cannot fire at 0ms";
    let guard = { clock; schedule = Schedule.difference schedule earlier } in
    (Schedule.union earlier schedule, { guard; expression = update.expression } :: rules)
  ) (Schedule.Never, []) updates in
  List.rev rules

let references ?states resolve =
  let rec visit result (expr : expr) =
    match expr.value with
    | Variable name when result && Option.fold ~none:false ~some:(Name_set.mem name) states -> []
    | Variable name -> resolve false name expr.span
    | Last name -> resolve true name expr.span
    | Unary (_, arg) -> visit false arg
    | Binary (_, left, right) -> visit false left @ visit false right
    | If (condition, yes, no) ->
        (match condition.value with
         | Boolean true -> visit result yes
         | Boolean false -> visit result no
         | _ -> visit false condition @ visit result yes @ visit result no)
    | Integer _ | Boolean _ | Retain -> []
  in
  visit (Option.is_some states)

let compatible error span guards =
  let possible clock =
    match List.filter_map (fun guard ->
      if guard.clock = clock then Some guard.schedule else None) guards with
    | [] -> true
    | set :: others ->
        let schedule = List.fold_left Schedule.intersection set others in
        Option.is_some (first error span schedule)
  in
  possible Module && possible State

let check_cycles error graph =
  let rec reachable next seen order name =
    if Name_set.mem name seen then (seen, order) else
    let seen, order = List.fold_left (fun (seen, order) name ->
      reachable next seen order name) (Name_set.add name seen, order) (next name) in
    (seen, name :: order)
  in
  let reverse = Names.fold (fun name edges reverse ->
    List.fold_left (fun reverse edge ->
      Names.update edge.target (fun users ->
        Some (name :: Option.value ~default:[] users)) reverse) reverse edges
  ) graph Names.empty in
  let next name = List.map (fun edge -> edge.target) (Names.find name graph) in
  let _, order = Names.fold (fun name _ (seen, order) ->
    reachable next seen order name) graph (Name_set.empty, []) in
  (* Reject a cycle only when its edge schedules can hold together. The two
     clocks are considered independently when their relative phase is unknown. *)
  let rec visit component root path guards name =
    let edges = Names.find name graph in
    List.iter (fun edge ->
      let guards = edge.guards @ guards in
      if Name_set.mem edge.target component && String.compare edge.target root >= 0 &&
         compatible error edge.span guards then (
        if edge.target = root then
          error edge.span ("cyclic dependency: " ^
                           String.concat " -> " (List.rev (root :: path)));
        if not (List.mem edge.target path) then
          visit component root (edge.target :: path) guards edge.target
      )) edges
  in
  let previous name = Option.value ~default:[] (Names.find_opt name reverse) in
  ignore (List.fold_left (fun seen root ->
    if Name_set.mem root seen then seen else
    let seen, members = reachable previous seen [] root in
    let component = Name_set.of_list members in
    List.iter (fun name -> visit component name [name] [] name) members;
    seen) Name_set.empty order)

let input_dependencies inputs graph name =
  let rec visit seen name =
    if Name_set.mem name seen then seen else
    let seen = Name_set.add name seen in
    let edges = Option.value ~default:[] (Names.find_opt name graph) in
    List.fold_left (fun seen edge -> visit seen edge.target) seen edges
  in
  Name_set.inter inputs (visit Name_set.empty name)

let split_items items =
  List.fold_right (fun item (decls, states) -> match item with
    | Declaration decl -> (decl :: decls, states)
    | State state -> (decls, state :: states)) items ([], [])

let check_names error kind name names span =
  if Name_set.mem name names then error span ("duplicate " ^ kind ^ ": " ^ name);
  Name_set.add name names

let availability error (port : port) =
  match int_of_string_opt port.available_from_ms with
  | Some time -> time
  | None -> error port.span "availability time is too large for initialization analysis"; 0

let rec switch_targets state_names (expr : expr) =
  match expr.value with
  | Retain -> [None]
  | Variable name when Name_set.mem name state_names -> [Some name]
  | If (condition, yes, no) ->
      (match condition.value with
       | Boolean true -> switch_targets state_names yes
       | Boolean false -> switch_targets state_names no
       | _ -> switch_targets state_names yes @ switch_targets state_names no)
  | _ -> None :: List.map Option.some (Name_set.elements state_names)

let check_module ~error ~get_child (m : module_) : summary =
  let port_type (port : port) = Typecheck.of_name ~error port.span port.typ in
  let input_names = List.fold_left (fun set (port : port) -> Name_set.add port.name set)
      Name_set.empty m.inputs in
  let ports = List.fold_left (fun set (port : port) ->
    check_names error "port" port.name set port.span) input_names m.outputs in
  let output_names = Name_set.diff ports input_names in
  let output_types = List.fold_left (fun types (port : port) ->
    Names.add port.name (port_type port) types) Names.empty m.outputs in
  let decls, states = split_items m.items in
  let state_names = List.fold_left (fun set (state : state) ->
    check_names error "state" state.name set state.span)
      Name_set.empty states in
  let attributes = List.fold_left (fun attributes state ->
    List.fold_left (fun attributes (decl : declaration) ->
      let add shared_type attributes name =
        (match Names.find_opt name attributes, shared_type with
         | Some None, Some _ | Some (Some _), None ->
             error decl.span ("value is declared both shared and non-shared: " ^ name)
         | Some (Some expected), Some actual ->
             Typecheck.expect ~error decl.span ~context:("shared value " ^ name)
               ~expected actual
         | _ -> ());
        Names.add name shared_type attributes
      in
      match decl.value with
      | Node { shared = true; name; typ; _ } ->
          add (Some (Typecheck.of_name ~error decl.span typ)) attributes name
      | Node { shared = false; name; _ } -> add None attributes name
      | Newnode { outputs; _ } -> List.fold_left (add None) attributes outputs
    ) attributes state.declarations) Names.empty states in
  let shared_types = Names.filter_map (fun _ typ -> typ) attributes in
  let shared_names = Names.fold (fun name _ names -> Name_set.add name names)
      shared_types Name_set.empty in
  let visible_names = Name_set.union output_names shared_names in
  let add name source typ span env =
    if Names.mem name env then error span ("duplicate value: " ^ name);
    Names.add name { source; typ; span } env
  in
  let add_definition name source typ span env =
    Option.iter (fun expected ->
      Typecheck.expect ~error span ~context:("output " ^ name) ~expected typ
    ) (Names.find_opt name output_types);
    add name source typ span env
  in
  let inputs = List.fold_left (fun env (port : port) ->
    add port.name Input (port_type port) port.span env) Names.empty m.inputs in
  let extend clock env decls =
    List.fold_left (fun env (decl : declaration) ->
      match decl.value with
      | Node { name; typ; updates; _ } ->
          let typ = Typecheck.of_name ~error decl.span typ in
          let rules = scheduled error clock updates in
          let schedule = List.fold_left (fun set rule ->
            Schedule.union set rule.guard.schedule) Schedule.Never rules in
          add_definition name (Node { rules; guard = { clock; schedule } }) typ decl.span env
      | Newnode { outputs; module_name; inputs } ->
          let child, summary = get_child decl.span module_name in
          if List.length inputs <> List.length child.inputs ||
             List.length outputs <> List.length child.outputs then
            error decl.span ("wrong number of inputs or outputs for module " ^ module_name);
          let args = List.combine child.inputs inputs in
          List.fold_left2 (fun env (output, port) requires ->
            let dependencies = List.filter_map (fun ((port : port), name) ->
              if Name_set.mem port.name requires then Some name else None) args in
            add_definition output (Child dependencies) (port_type port) decl.span env
          ) env (List.combine outputs child.outputs) summary
    ) env decls
  in
  let globals = extend Module inputs decls in
  List.iter (fun (port : port) ->
    if not (Names.mem port.name globals || Names.mem port.name attributes) then
      error port.span ("output is not defined in the module or any state: " ^ port.name)
  ) m.outputs;
  let reads ?states expression =
    references ?states (fun last value span ->
      let read = { Initialization.value; span } in
      [if last then Either.Right read else Either.Left read]) expression
    |> List.partition_map Fun.id
  in
  let initialization_frame env declarations =
    List.fold_left (fun (frame : Initialization.frame) (decl : declaration) ->
      match decl.value with
      | Node { name; _ } ->
          (match (Names.find name env).source with
           | Node { rules; _ } ->
               let updates = List.map (fun (rule : rule) ->
                 let reads, previous_reads = reads rule.expression in
                 { Initialization.when_ = rule.guard.schedule; result = name;
                   reads; previous_reads }) rules in
               { frame with updates = updates @ frame.updates }
           | _ -> assert false)
      | Newnode { outputs; module_name; inputs = actuals } ->
          let child, summary = get_child decl.span module_name in
          let arguments = List.map2 (fun (port : port) value ->
            (port.name, availability error port, { Initialization.value; span = decl.span })
          ) child.inputs actuals in
          let obligations = List.map (fun (formal, time, (actual : Initialization.use)) ->
            { Initialization.when_ = Schedule.At time; needs = actual;
              message = Printf.sprintf "input %s of %s requires an initialized value for %s"
                formal module_name actual.value }) arguments in
          let updates = List.map2 (fun ((port : port), result) dependencies ->
            let time = availability error port in
            (* Earlier requirements have already been checked; later ones cannot
               be needed to establish this guarantee. Tied requirements can be
               supplied by updates elsewhere at the same logical time. *)
            let reads = List.filter_map (fun (formal, required_at, actual) ->
              if required_at = time && Name_set.mem formal dependencies then Some actual else None
            ) arguments in
            { Initialization.when_ = Schedule.At time; result; reads; previous_reads = [] }
          ) (List.combine child.outputs outputs) summary in
          { frame with updates = updates @ frame.updates;
            requirements = obligations @ frame.requirements }
    ) Initialization.empty declarations
  in
  let check_state state =
    let local_decls, switch = match state with
      | None -> ([], [])
      | Some state -> (state.declarations, scheduled error State state.switches)
    in
    let env = extend State globals local_decls in
    let env = List.fold_left (fun env (port : port) ->
      if Names.mem port.name env then env
      else add port.name Held (Names.find port.name output_types) port.span env
    ) env m.outputs in
    let env = Names.fold (fun name typ env ->
      if Names.mem name env then env else add name Held typ m.span env
    ) shared_types env in
    let global_scope = Names.filter (fun name _ ->
      Names.mem name globals || Name_set.mem name visible_names) env in
    let lookup scope name span =
      match Names.find_opt name scope with
      | Some binding -> binding
      | None -> error span ("unknown time-varying value: " ^ name); assert false
    in
    let lookup_type scope name span = (lookup scope name span).typ in
    let check_declaration scope (decl : declaration) = match decl.value with
      | Node { name; updates; _ } ->
          let expected = lookup_type scope name decl.span in
          List.iter (fun (update : update) ->
            Typecheck.value ~error ~lookup:(lookup_type scope) ~context:("update of " ^ name)
              ~expected update.expression) updates
      | Newnode { module_name; inputs; _ } ->
          let child, _ = get_child decl.span module_name in
          List.iter2 (fun (formal : port) actual ->
            let typ = lookup_type scope actual decl.span in
            Typecheck.expect ~error decl.span
              ~context:(Printf.sprintf "input %s of %s (argument %s)" formal.name module_name actual)
              ~expected:(port_type formal) typ) child.inputs inputs
    in
    List.iter (check_declaration global_scope) decls;
    List.iter (check_declaration env) local_decls;
    Option.iter (fun state -> List.iter (fun (update : update) ->
      Typecheck.switch ~error ~lookup:(lookup_type env)
        ~is_state:(fun name -> Name_set.mem name state_names) update.expression) state.switches) state;
    let graph = ref Names.empty in
    let check_last ~name ~span ~read binding =
      if Name_set.mem name input_names || Name_set.mem name output_names then
        error span ("@last is unavailable for input or output " ^ name);
      match binding.source with
      | Input | Child _ -> error span ("@last is unavailable for input or output " ^ name)
      | Held -> error span (name ^ "@last has no simultaneous update in this state")
      | Node { guard = write; _ } ->
          if read.clock <> write.clock then
            error span ("cannot prove a simultaneous update for " ^ name ^ "@last across clocks");
          match first error span (Schedule.difference read.schedule write.schedule) with
           | Some time ->
               error span (Printf.sprintf "%s@last has no simultaneous update at %dms" name time)
           | None -> ()
    in
    let edges_for_rule ?states scope rule =
      if not (compatible error rule.expression.span [rule.guard]) then [] else
      references ?states (fun last name span ->
        let binding = lookup scope name span in
        if last then (check_last ~name ~span ~read:rule.guard binding; []) else
        let guards = match binding.source with
          | Input | Held | Child _ -> [rule.guard]
          | Node { guard; _ } -> [rule.guard; guard]
        in
        [{ target = name; guards; span }]) rule.expression
    in
    Names.iter (fun owner binding ->
      let scope = if Names.mem owner globals then global_scope else env in
      let edges = match binding.source with
        | Input | Held -> []
        | Node { rules; _ } -> List.concat_map (edges_for_rule scope) rules
        | Child dependencies ->
            List.map (fun name ->
              let target = lookup scope name binding.span in
              let guards = match target.source with
                | Node { guard; _ } -> [guard]
                | Input | Held | Child _ -> []
              in
              { target = name; guards; span = binding.span }) dependencies
      in
      graph := Names.add owner edges !graph
    ) env;
    List.iter (fun rule -> ignore (edges_for_rule ~states:state_names env rule)) switch;
    check_cycles error !graph;
    let summary = List.map (fun (port : port) ->
      input_dependencies input_names !graph port.name) m.outputs in
    let frame = Option.map (fun (state : state) ->
      let frame = initialization_frame env local_decls in
      let switches = List.map (fun (rule : rule) ->
        let reads, previous_reads = reads ~states:state_names rule.expression in
        { Initialization.when_ = rule.guard.schedule;
          reads; previous_reads;
          targets = switch_targets state_names rule.expression }) switch in
      (state.name, { frame with switches })) state in
    (summary, frame)
  in
  let configurations = match states with [] -> [None] | _ -> List.map Option.some states in
  let summary, frames = List.fold_left (fun (summary, frames) state ->
    let deps, frame = check_state state in
    (List.map2 Name_set.union summary deps, Option.to_list frame @ frames)
  ) (List.map (fun _ -> Name_set.empty) m.outputs, []) configurations in
  let global = initialization_frame globals decls in
  let input_updates = List.map (fun (port : port) ->
    { Initialization.when_ = Schedule.At (availability error port);
      result = port.name; reads = []; previous_reads = [] }) m.inputs in
  let output_guarantees = List.map (fun (port : port) ->
    { Initialization.when_ = Schedule.At (availability error port);
      needs = { value = port.name; span = port.span };
      message = "output " ^ port.name ^ " is not guaranteed to be initialized" }) m.outputs in
  let global = { global with updates = input_updates @ global.updates;
                            requirements = output_guarantees @ global.requirements } in
  let persistent = List.map fst (Names.bindings globals) @ Name_set.elements visible_names in
  Initialization.check ~error ~span:m.span ~persistent ~initial:m.initial_state ~global ~states:frames;
  summary

let check sources =
  try
    let modules = List.fold_left (fun modules (filename, (m : module_)) ->
      if Names.mem m.name modules then fail filename m.span ("duplicate module: " ^ m.name);
      Names.add m.name (filename, m) modules) Names.empty sources in
    let completed = Hashtbl.create (List.length sources) in
    let rec analyze active filename (m : module_) =
      match Hashtbl.find_opt completed m.name with
      | Some summary -> summary
      | None ->
          let active = Name_set.add m.name active in
          let error = fail filename in
          let get_child span name =
            if Name_set.mem name active then error span ("cyclic module dependency: " ^ name);
            match Names.find_opt name modules with
            | None -> fail filename span ("unknown module: " ^ name)
            | Some (filename, child) -> (child, analyze active filename child)
          in
          let summary = check_module ~error ~get_child m in
          Hashtbl.add completed m.name summary;
          summary
    in
    List.iter (fun (filename, m) -> ignore (analyze Name_set.empty filename m)) sources;
    Ok ()
  with Diagnostic.Error error -> Error error
