module Values = Set.Make (String)

type use = { value : string; span : Ast.span }
type update = {
  when_ : Schedule.t;
  result : string;
  reads : use list;
  previous_reads : use list;
}
type requirement = { when_ : Schedule.t; needs : use; message : string }

type switch = {
  when_ : Schedule.t;
  reads : use list;
  previous_reads : use list;
  targets : string option list; (* None means retain. *)
}

type frame = {
  updates : update list;
  requirements : requirement list;
  switches : switch list;
}

let empty = { updates = []; requirements = []; switches = [] }

type timeline = { frame : frame; events : Schedule.t; prefix : int; period : int }

let timeline frame =
  let schedules =
    List.map (fun (u : update) -> u.when_) frame.updates
    @ List.map (fun (r : requirement) -> r.when_) frame.requirements
    @ List.map (fun (s : switch) -> s.when_) frame.switches
  in
  let events = List.fold_left Schedule.union Schedule.Never schedules in
  let prefix, period = Schedule.bounds events in
  { frame; events; prefix; period }

(* Membership on each clock is periodic after its finite prefix. Folding the
   two clocks separately preserves their alignment while bounding the search. *)
let phase timeline time =
  if time < timeline.prefix then time
  else timeline.prefix + (time - timeline.prefix) mod timeline.period

type position = {
  state : string option;
  time : int;
  entered : int;
  module_due : bool;
  initialized : Values.t;
  entries : (int * string) list;
}

let check ~error ~span ~persistent ~initial ~global ~states =
  let fail_at position span message =
    let state = match position.state with None -> "" | Some name -> " in state " ^ name in
    let path = match List.rev position.entries with
      | (_, initial) :: (_ :: _ as transitions) ->
          let steps = List.map (fun (time, name) ->
            Printf.sprintf " --%dms--> %s" time name) transitions in
          " (transition path: " ^ initial ^ String.concat "" steps ^ ")"
      | _ -> ""
    in
    error span (Printf.sprintf "%s at %dms%s%s" message position.time state path)
  in
  let read_error name = "no initialized value is guaranteed for " ^ name in
  let missing initialized reads =
    List.find_opt (fun read -> not (Values.mem read.value initialized)) reads
  in
  let check_previous position reads =
    Option.iter (fun read ->
      fail_at position read.span ("no previous value is guaranteed for " ^ read.value ^ "@last")
    ) (missing position.initialized reads)
  in
  let rec apply_updates position requirements initialized = function
    | [] -> initialized
    | updates ->
        let completed, blocked = List.partition (fun (update : update) ->
          Option.is_none (missing initialized update.reads)) updates in
        match completed, blocked with
        | [], update :: _ ->
            let read = Option.get (missing initialized update.reads) in
            let message = match List.find_opt (fun req -> req.needs = read) requirements with
              | Some req -> req.message
              | None -> read_error read.value in
            fail_at position read.span message;
            initialized
        | _ ->
            let initialized = List.fold_left (fun values (update : update) ->
              Values.add update.result values) initialized completed in
            apply_updates position requirements initialized blocked
  in
  try
    let global = timeline global in
    let no_state = timeline empty in
    let states = List.map (fun (name, frame) -> (name, timeline frame)) states in
    let local = function None -> no_state | Some state -> List.assoc state states in
    let persistent = Values.of_list persistent in
    let pending = Queue.create () in
    let visited = Hashtbl.create 32 in
    let enqueue position =
      let local = local position.state in
      let key = (position.state, phase global position.time,
                 phase local (position.time - position.entered),
                 position.module_due, Values.elements position.initialized) in
      if not (Hashtbl.mem visited key) then (
        if Hashtbl.length visited >= 1_000_000 then raise Schedule.Limit;
        Hashtbl.add visited key ();
        Queue.add position pending)
    in
    let advance position =
      let local = local position.state in
      let next_module = Schedule.next global.events (Schedule.add position.time 1) in
      let next_state = Schedule.next local.events (Schedule.add (position.time - position.entered) 1)
        |> Option.map (Schedule.add position.entered) in
      let next = match next_module, next_state with
        | None, other | other, None -> other
        | Some a, Some b -> Some (min a b)
      in
      Option.iter (fun time -> enqueue { position with time; module_due = true }) next
    in
    let entries = List.map (fun state -> (0, state)) (Option.to_list initial) in
    enqueue { state = initial; time = 0; entered = 0; module_due = true;
              initialized = Values.empty; entries };
    while not (Queue.is_empty pending) do
      let position = Queue.take pending in
      let local = local position.state in
      let local_time = position.time - position.entered in
      let frames =
        if position.module_due then [global.frame, position.time; local.frame, local_time]
        else [local.frame, local_time]
      in
      let updates = List.concat_map (fun (frame, time) ->
        List.filter (fun (u : update) -> Schedule.contains u.when_ time) frame.updates) frames in
      let requirements = List.concat_map (fun (frame, time) ->
        List.filter (fun (req : requirement) -> Schedule.contains req.when_ time)
          frame.requirements) frames in
      List.iter (fun (update : update) -> check_previous position update.previous_reads) updates;
      let initialized = apply_updates position requirements position.initialized updates in
      List.iter (fun req ->
        if not (Values.mem req.needs.value initialized) then
          fail_at position req.needs.span req.message) requirements;
      let updated = { position with initialized } in
      match List.find_opt (fun (rule : switch) -> Schedule.contains rule.when_ local_time)
              local.frame.switches with
      | None -> advance updated
      | Some rule ->
          check_previous position rule.previous_reads;
          Option.iter (fun read -> fail_at updated read.span (read_error read.value))
            (missing initialized rule.reads);
          List.iter (function
            | None -> advance updated
            | Some state -> enqueue {
                state = Some state; time = position.time; entered = position.time;
                module_due = false; initialized = Values.inter persistent initialized;
                entries = (position.time, state) :: position.entries;
              }) rule.targets
    done
  with Schedule.Limit ->
    error span "initialization analysis exceeded its timing or state-space range"
