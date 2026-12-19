open Tstorm

let check ?error source =
  let filename = "dependency.tstorm" in
  let modules = match Parser.parse_string ~filename source with
    | Ok modules -> modules
    | Error diagnostic -> failwith (Diagnostic.to_string diagnostic)
  in
  let result = Dependency.check (List.map (fun m -> (filename, m)) modules) in
  match error, result with
  | None, Ok () -> ()
  | Some prefix, Error diagnostic
    when diagnostic.filename = filename && String.starts_with ~prefix diagnostic.message -> ()
  | _, Ok () -> failwith "expected a dependency error"
  | _, Error diagnostic -> failwith (Diagnostic.to_string diagnostic)

let () =
  check ~error:"cyclic dependency:" {|
module m in out
node a : Int = { 10ms => b }
node b : Int = { 10ms => a }
|};
  check {|
module m in out
node a : Int = { 1ms => 0; 10ms => b; 20ms => 0 }
node b : Int = { 1ms => 0; 10ms => 0; 20ms => a }
|};
  check {|
module m in out x { 10ms } : Int y { 10ms } : Int init a
state a {
  node x : Int = { 10ms => 1 }
  node y : Int = { 10ms => x }
  switch: { 10ms => b }
}
state b {
  node x : Int = { 10ms => y }
  node y : Int = { 10ms => 1 }
  switch: { 10ms => @retain }
}
|};
  check ~error:"cyclic dependency:" {|
module m in out x { 10ms } : Int init a
node y : Int = { 10ms => x }
state a {
  node x : Int = { 10ms => y }
  switch: { 10ms => @retain }
}
|};
  check {|
module m in out
node a : Int = { 10ms => 0; 10ms * @n + 10ms => a@last + 1 }
|};
  check ~error:"no previous value" {|
module m in out
node a : Int = { 10ms * @n + 10ms => a@last + 1 }
|};
  check ~error:"a@last has no simultaneous update at 15ms" {|
module m in out
node a : Int = { 10ms * @n + 10ms => 0 }
node b : Int = { 15ms => a@last }
|};
  check {|
module m in out
node a : Int = { 10ms * @n + 10ms => 0 }
node b : Int = { (10ms * @n + 10ms) but not(10ms) => a@last }
|};
  check ~error:"@last is unavailable for input or output a" {|
module m in a { 0ms } : Int out
node b : Int = { 10ms => a@last }
|};
  check ~error:"@last is unavailable for input or output a" {|
module m in out a { 10ms } : Int
node a : Int = { 10ms => 0 }
node b : Int = { 10ms => a@last }
|};
  check ~error:"no previous value" {|
module m in out init a
state a {
  node value : Int = { 10ms * @n + 10ms => value@last + 1 }
  switch: { 20ms => a }
}
|};
  let parent = {|
module parent in a { 0ms } : Int out y { 10ms } : Int
newnode (x, y) = child(a, b)
node b : Int = { 10ms => x }
|} in
  let child x = {|
module child in a { 0ms } : Int b { 10ms } : Int out x { 10ms } : Int y { 10ms } : Int
node local : Int = { 10ms => |} ^ x ^ {| }
node x : Int = { 10ms => local }
node y : Int = { 10ms => b }
|} in
  check (parent ^ child "a");
  check ~error:"cyclic dependency:" (parent ^ child "b");
  check ~error:"a period must be positive" {|
module m in out
node a : Int = { 0ms * @n + 10ms => 0 }
|};
  check ~error:"an update rule cannot fire at 0ms" {|
module m in out
node value : Int = { 0ms => 1 }
|};
  check ~error:"an update rule cannot fire at 0ms" {|
module m in out value { 10ms } : Int init active
node value : Int = { 10ms => 1 }
state active { switch: { 0ms => active } }
|};
  check ~error:"an update rule cannot fire at 0ms" {|
module m in out init active
state active { switch: { 20ms or 10ms * @n + 0ms => @retain } }
|};
  check {|
module m in source { 0ms } : Int out value { 10ms } : Int
node value : Int = { (10ms * @n + 0ms) but not(0ms) => source }
|};
  check ~error:"unknown time-varying value: hidden" {|
module m in out init a
node global : Int = { 10ms => hidden }
state a {
  node hidden : Int = { 10ms => 0 }
  switch: { 10ms => @retain }
}
|}

let () =
  check ~error:"unknown time-varying value: missing" {|
module m in out
node x : Int = { 10ms => if True then 1 else missing }
|};
  check ~error:"unknown time-varying value: missing" {|
module m in out
newnode () = child(missing)
module child in unused { 0ms } : Int out
|};
  check ~error:"duplicate port: x" {|
module m in x { 0ms } : Int out x { 10ms } : Int
|};
  check ~error:"duplicate value: x" {|
module m in out init a
node x : Int = { 10ms => 1 }
state a { node x : Int = { 10ms => 2 } switch: { 10ms => @retain } }
|};
  check ~error:"value is declared both shared and non-shared: x" {|
module m in out init a
state a { shared node x : Int = { 10ms => 1 } switch: { 10ms => b } }
state b { node x : Int = { 10ms => 2 } switch: { 10ms => @retain } }
|};
  check {|
module m in out init a
state a { node x : Int = { 10ms => 1 } switch: { 10ms => b } }
state b { node x : Int = { 10ms => 2 } switch: { 10ms => @retain } }
|}

let () =
  check {|
module m in out value { 10ms } : Int init a
state a {
  node value : Int = { 10ms => 1 }
  switch: { 10ms => b }
}
state b {
  node saved : Int = { 10ms => value }
  switch: { 10ms => @retain }
}
|};
  check {|
module m in out value { 10ms } : Int init a
node value : Int = { 10ms => 1 }
state a { switch: { 10ms => @retain } }
|};
  check ~error:"output is not defined in the module or any state: value" {|
module m in out value { 10ms } : Int init a
state a { switch: { 10ms => @retain } }
|}

let () =
  check ~error:"no initialized value is guaranteed for value at 5ms" {|
module m in out
node value : Int = { 10ms => 1 }
node early : Int = { 5ms => value }
|};
  check ~error:"no initialized value is guaranteed for value at 15ms in state b" {|
module m in choose { 0ms } : Bool out value { 20ms } : Int init a
node copy : Int = { 15ms => value }
state a {
  node value : Int = { 10ms => 1 }
  switch: { 5ms => if choose then b else @retain }
}
state b { switch: { 30ms => @retain } }
|};
  check {|
module m in out value { 15ms } : Int init a
node copy : Int = { 15ms => value }
state a {
  node value : Int = { 10ms => 1 }
  switch: { 10ms => b }
}
state b {
  node copy_in_b : Int = { 5ms => value }
  switch: { 10ms => @retain }
}
|};
  check ~error:"output value is not guaranteed to be initialized at 5ms" {|
module m in out value { 5ms } : Int
node value : Int = { 10ms => 1 }
|};
  check ~error:"no initialized value is guaranteed for value at 5ms" {|
module m in value { 10ms } : Int out
node early : Int = { 5ms => value }
|};
  check ~error:"input x of child requires an initialized value for actual at 15ms in state active" {|
module parent in out init idle
state idle { switch: { 10ms => active } }
state active {
  newnode (result) = child(actual)
  node actual : Int = { 6ms => 1 }
  switch: { 20ms => @retain }
}
module child in x { 5ms } : Int out y { 5ms } : Int
node y : Int = { 5ms => x }
|};
  check {|
module parent in out init idle
state idle { switch: { 10ms => active } }
state active {
  newnode (result) = child(actual)
  node actual : Int = { 5ms => 1 }
  node copied : Int = { 5ms => result }
  switch: { 20ms => @retain }
}
module child in x { 5ms } : Int out y { 5ms } : Int
node y : Int = { 5ms => x }
|};
  check ~error:"output value is not guaranteed to be initialized at 12ms in state a" {|
module m in out value { 12ms } : Int init a
state a {
  node value : Int = { 10ms => 1 }
  switch: { 5ms => a }
}
|}

let () =
  check {|
module m in enabled { 0ms } : Bool out result { 10ms } : Int init active
node counter : Int = { 5ms => 0; 10ms * @n + 10ms => counter@last + 1 }
state active {
  node result : Int = { 10ms => if enabled == True then -counter else counter % 2 }
  switch: { 10ms => if !enabled || counter < 0 then idle else @retain }
}
state idle { switch: { 10ms => if not enabled then @retain else active } }
|};
  check ~error:"unknown type: Float" {|
module m in value { 0ms } : Float out
|};
  check ~error:"unknown type: Float" {|
module m in out
node value : Float = { 10ms => 0 }
|};
  check ~error:"update of value: expected Int, found Bool" {|
module m in out
node value : Int = { 10ms => True }
|};
  check ~error:"left operand of +: expected Int, found Bool" {|
module m in out
node value : Int = { 10ms => True + 1 }
|};
  check ~error:"right operand of ==: expected Int, found Bool" {|
module m in out
node value : Bool = { 10ms => 1 == False }
|};
  check ~error:"if condition: expected Bool, found Int" {|
module m in out
node value : Int = { 10ms => if 0 then 1 else 2 }
|};
  check ~error:"else branch of if: expected Int, found Bool" {|
module m in out
node value : Int = { 10ms => if True then 1 else False }
|};
  check ~error:"operand of !: expected Bool, found Int" {|
module m in out
node value : Int = { 5ms => 0; 10ms => if !value@last then 1 else 0 }
|};
  check ~error:"switch result must name a state or be @retain" {|
module m in out init active
state active { switch: { 10ms => True } }
|};
  check ~error:"unknown state in switch result: absent" {|
module m in out init active
state active { switch: { 10ms => if True then @retain else absent } }
|};
  check ~error:"@retain can only be the result of a switch rule" {|
module m in out
node value : Int = { 10ms => @retain }
|};
  check ~error:"output value: expected Int, found Bool" {|
module m in out value { 10ms } : Int init active
state active {
  node value : Bool = { 10ms => True }
  switch: { 10ms => @retain }
}
|};
  check ~error:"input expected of child (argument actual): expected Int, found Bool" {|
module parent in actual { 0ms } : Bool out
newnode () = child(actual)
module child in expected { 0ms } : Int out
|};
  check ~error:"output value: expected Int, found Bool" {|
module parent in out value { 10ms } : Int
newnode (value) = child()
module child in out value { 10ms } : Bool
node value : Bool = { 10ms => True }
|};
  check ~error:"shared value shared_value: expected Int, found Bool" {|
module m in out init active
state active {
  shared node shared_value : Int = { 10ms => 0 }
  switch: { 10ms => idle }
}
state idle {
  shared node shared_value : Bool = { 10ms => False }
  switch: { 10ms => @retain }
}
|}

let () =
  check {|
module m in out value { 12ms } : Int init warmup
state warmup {
  shared node saved : Int = { 5ms => 1 }
  switch: { 5ms => active }
}
state active {
  node value : Int = { 7ms => saved }
  switch: { 7ms => if saved == 1 then @retain else warmup }
}
|};
  check {|
module m in out value { 12ms } : Int init warmup
node value : Int = { 12ms => saved }
state warmup {
  shared node saved : Int = { 5ms => 1 }
  switch: { 5ms => active }
}
state active { switch: { 20ms => @retain } }
|};
  check ~error:("no initialized value is guaranteed for saved at 17ms in state active" ^
                " (transition path: warmup --5ms--> bypass --12ms--> active)") {|
module m in choose { 0ms } : Bool out init warmup
state warmup {
  shared node saved : Int = { 10ms => 1 }
  switch: { 5ms => if choose then bypass else @retain; 10ms => active }
}
state bypass { switch: { 7ms => active } }
state active { switch: { 5ms => if saved == 1 then @retain else warmup } }
|};
  check ~error:("no initialized value is guaranteed for ready at 6ms in state active" ^
                " (transition path: warmup --5ms--> active)") {|
module m in choose { 0ms } : Bool ready { 9ms } : Bool out init warmup
state warmup { switch: { 5ms => if choose then active else @retain; 10ms => active } }
state active { switch: { 1ms => if ready then @retain else warmup } }
|};
  check ~error:("output value is not guaranteed to be initialized at 20ms in state waiting" ^
                " (transition path: warmup --7ms--> waiting)") {|
module m in choose { 0ms } : Bool out value { 20ms } : Int init warmup
state warmup { switch: { 7ms => waiting } }
state waiting { switch: { 5ms * @n + 5ms => if choose then ready else @retain } }
state ready {
  node value : Int = { 2ms => 1 }
  switch: { 2ms => @retain }
}
|};
  check {|
module m in out value { 12ms } : Int init warmup
state warmup { switch: { 5ms => active; 8ms => bypass } }
state active {
  node value : Int = { 7ms => 1 }
  switch: { 7ms => @retain }
}
state bypass { switch: { 20ms => @retain } }
|};
  check {|
module m in out value { 10ms } : Int init warmup
state warmup {
  shared node saved : Int = { 5ms => 1 }
  switch: { 5ms => active }
}
state active {
  shared node saved : Int = { 5ms => saved@last + 1 }
  node value : Int = { 5ms => saved }
  switch: { 5ms => if saved@last == 1 then @retain else warmup }
}
|};
  check ~error:("no previous value is guaranteed for saved@last at 10ms in state active" ^
                " (transition path: warmup --5ms--> active)") {|
module m in out init warmup
state warmup {
  shared node saved : Int = { 6ms => 1 }
  switch: { 5ms => active }
}
state active {
  shared node saved : Int = { 5ms => saved@last + 1 }
  switch: { 5ms => @retain }
}
|};
  check ~error:"saved@last has no simultaneous update in this state" {|
module m in out init warmup
state warmup {
  shared node saved : Int = { 5ms => 1 }
  switch: { 5ms => active }
}
state active {
  node value : Int = { 5ms => saved@last }
  switch: { 5ms => @retain }
}
|}

let () =
  let child = {|
module child in input { 2ms } : Int out value { 2ms } : Int
node value : Int = { 2ms => input }
|} in
  let parent update_time = {|
module parent in out result { 7ms } : Int init warmup
state warmup {
  shared node saved : Int = { |} ^ update_time ^ {| => 1 }
  switch: { 5ms => active }
}
state active {
  newnode (result) = child(saved)
  switch: { 10ms => @retain }
}
|} in
  check (parent "5ms" ^ child);
  check ~error:("input input of child requires an initialized value for saved at 7ms in state active" ^
                " (transition path: warmup --5ms--> active)") (parent "6ms" ^ child)
