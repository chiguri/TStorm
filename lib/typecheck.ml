open Ast

type t = Int | Bool

let name = function Int -> "Int" | Bool -> "Bool"

let of_name ~error span = function
  | "Int" -> Int
  | "Bool" -> Bool
  | typ -> error span ("unknown type: " ^ typ); assert false

let expect ~error span ~context ~expected actual =
  if expected <> actual then
    error span (Printf.sprintf "%s: expected %s, found %s"
      context (name expected) (name actual))

let rec infer ~error ~lookup (expr : expr) =
  let infer = infer ~error ~lookup in
  let require context expected expr =
    let actual = infer expr in
    expect ~error expr.span ~context ~expected actual
  in
  match expr.value with
  | Integer _ -> Int
  | Boolean _ -> Bool
  | Variable id | Last id -> lookup id expr.span
  | Retain ->
      error expr.span "@retain can only be the result of a switch rule";
      assert false
  | Unary (op, operand) ->
      let typ = match op with
        | "-" -> Int
        | "!" | "not" -> Bool
        | _ -> error expr.span ("unknown unary operator: " ^ op); assert false
      in
      require ("operand of " ^ op) typ operand;
      typ
  | Binary (op, left, right) ->
      let operands typ =
        require ("left operand of " ^ op) typ left;
        require ("right operand of " ^ op) typ right
      in
      (match op with
       | "+" | "-" | "*" | "/" | "%" -> operands Int; Int
       | "<" | "<=" | ">" | ">=" -> operands Int; Bool
       | "&&" | "||" -> operands Bool; Bool
       | "==" | "!=" ->
           let typ = infer left in
           require ("right operand of " ^ op) typ right;
           Bool
       | _ -> error expr.span ("unknown binary operator: " ^ op); assert false)
  | If (condition, yes, no) ->
      require "if condition" Bool condition;
      let typ = infer yes in
      require "else branch of if" typ no;
      typ

let value ~error ~lookup ~context ~expected (expr : expr) =
  let actual = infer ~error ~lookup expr in
  expect ~error expr.span ~context ~expected actual

let rec switch ~error ~lookup ~is_state (expr : expr) =
  let check = switch ~error ~lookup ~is_state in
  match expr.value with
  | Retain -> ()
  | Variable id when is_state id -> ()
  | If (condition, yes, no) ->
      value ~error ~lookup ~context:"if condition" ~expected:Bool condition;
      check yes;
      check no
  | Variable id -> error expr.span ("unknown state in switch result: " ^ id)
  | _ -> error expr.span "switch result must name a state or be @retain"
