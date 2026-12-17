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
