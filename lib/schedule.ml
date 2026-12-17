open Ast

type t =
  | Never
  | At of int
  | Every of int * int
  | Union of t * t
  | Intersection of t * t
  | Difference of t * t

exception Limit

let union a b = match a, b with Never, t | t, Never -> t | _ -> Union (a, b)
let intersection a b = match a, b with Never, _ | _, Never -> Never | _ -> Intersection (a, b)
let difference a b =
  if a = b then Never else match a, b with Never, _ -> Never | t, Never -> t | _ -> Difference (a, b)

let rec of_ast ~error (timing : timing) =
  let number s =
    match int_of_string_opt s with
    | Some n -> n
    | None -> error timing.span "time is too large for dependency analysis"; 0
  in
  let convert = of_ast ~error in
  match timing.value with
  | Once t -> At (number t)
  | Periodic { period_ms; offset_ms } ->
      let period = number period_ms in
      if period = 0 then error timing.span "a period must be positive";
      Every (period, number offset_ms)
  | Ast.Union (a, b) -> union (convert a) (convert b)
  | Ast.Intersection (a, b) -> intersection (convert a) (convert b)
  | Ast.Difference (a, b) -> difference (convert a) (convert b)

let rec contains t n = match t with
  | Never -> false
  | At time -> n = time
  | Every (period, offset) -> n >= offset && (n - offset) mod period = 0
  | Union (a, b) -> contains a n || contains b n
  | Intersection (a, b) -> contains a n && contains b n
  | Difference (a, b) -> contains a n && not (contains b n)

let add a b = if a > max_int - b then raise Limit else a + b

let rec gcd a b = if b = 0 then a else gcd b (a mod b)

(* After all offsets and one-shot events, membership repeats every common period. *)
let rec bounds = function
  | Never -> (0, 1)
  | At t -> (add t 1, 1)
  | Every (period, offset) -> (offset, period)
  | Union (a, b) | Intersection (a, b) | Difference (a, b) ->
      let start_a, pa = bounds a and start_b, pb = bounds b in
      let factor = pa / gcd pa pb in
      if factor > max_int / pb then raise Limit;
      (max start_a start_b, factor * pb)

let rec candidate t from = match t with
  | Never -> None
  | At time -> if time >= from then Some time else None
  | Every (period, offset) ->
      if from <= offset then Some offset else
      let remainder = (from - offset) mod period in
      Some (if remainder = 0 then from else add from (period - remainder))
  | Union (a, b) ->
      (match candidate a from, candidate b from with
       | None, other | other, None -> other
       | Some x, Some y -> Some (min x y))
  | Intersection (a, b) ->
      (match candidate a from, candidate b from with
       | Some x, Some y -> Some (max x y)
       | _ -> None)
  | Difference (a, _) -> candidate a from

let next t from =
  let rec search remaining limit time =
    if remaining = 0 then raise Limit;
    match candidate t time with
    | None -> None
    | Some n when Option.fold ~none:false ~some:(fun end_ -> n >= end_) limit -> None
    | Some n when contains t n -> Some n
    | Some n ->
        let limit = match limit with
          | Some _ -> limit
          | None -> let start, period = bounds t in Some (add (max from start) period)
        in
        search (remaining - 1) limit (add n 1)
  in
  search 1_000_000 None from

let first t = next t 0
