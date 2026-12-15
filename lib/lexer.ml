open Ast

type kind = Word of string | Number of string | Symbol of string | Eof
type token = { kind : kind; span : span }

let reserved = [
  "module"; "in"; "out"; "init"; "state"; "node"; "shared";
  "newnode"; "switch"; "if"; "then"; "else"; "or"; "and";
  "but"; "not"; "True"; "False"; "ms"; "s"; "us"
]

let tokenize ~filename source =
  let size = String.length source in
  let offset = ref 0 and line = ref 1 and column = ref 1 in
  let position () = { offset = !offset; line = !line; column = !column } in
  let advance () =
    if source.[!offset] = '\n' then (incr line; column := 1)
    else incr column;
    incr offset
  in
  let is_letter = function 'a'..'z' | 'A'..'Z' | '_' -> true | _ -> false in
  let is_digit = function '0'..'9' -> true | _ -> false in
  let scan predicate =
    let first = !offset in
    while !offset < size && predicate source.[!offset] do advance () done;
    String.sub source first (!offset - first)
  in
  let rec loop acc =
    if !offset = size then
      let pos = position () in
      Array.of_list (List.rev ({ kind = Eof; span = { start = pos; stop = pos } } :: acc))
    else match source.[!offset] with
    | ' ' | '\t' | '\r' | '\n' -> advance (); loop acc
    | '#' ->
        ignore (scan (fun c -> c <> '\n')); loop acc
    | c ->
        let start = position () in
        let kind =
          if is_letter c then Word (scan (fun c -> is_letter c || is_digit c))
          else if is_digit c then Number (scan is_digit)
          else if c = '@' then (
            advance ();
            let name = scan is_letter in
            if not (List.mem name ["n"; "last"; "retain"]) then
              raise (Diagnostic.Error { filename; span = { start; stop = position () };
                message = "unknown annotation @" ^ name });
            Symbol ("@" ^ name))
          else
            let pair = if !offset + 1 < size then String.sub source !offset 2 else "" in
            if List.mem pair ["=>"; "=="; "!="; "<="; ">="; "&&"; "||"] then
              (advance (); advance (); Symbol pair)
            else if String.contains "{}():,;=+-*/%<>!" c then
              (advance (); Symbol (String.make 1 c))
            else (
              advance ();
              raise (Diagnostic.Error { filename; span = { start; stop = position () };
                message = Printf.sprintf "unexpected character %C" c }))
        in
        loop ({ kind; span = { start; stop = position () } } :: acc)
  in
  loop []
