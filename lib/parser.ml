open! Core
open Angstrom

let ws = skip_while Char.is_whitespace

(* Every parser below consumes the whitespace that follows it, so each one may
   assume it starts on a real character. *)
let lexeme p = p <* ws
let token s = lexeme (string s)
let parens p = token "(" *> p <* token ")"
let integer = lexeme (take_while1 Char.is_digit) >>| fun s -> Ast.Int (Int.of_string s)
let bool = token "true" <|> token "false" >>| fun s -> Ast.Bool (Bool.of_string s)
let var = lexeme (take_while1 Char.is_alphanum) >>| fun s -> Ast.Var s

(* let if_ p = *)
(*   token "if" *)
(*   *> (p *)
(*       >>= fun cond -> *)
(*       p <* token "then" >>= fun b1 -> p <* token "else" >>= fun b2 -> return (cond, b1, b2) *)
(*      ) >>| fun (cond, b1, b2) -> Ast.If (cond, b1, b2) *)
(* ;; *)

let if_ expr =
  token "if" *> expr <* token "then"
       >>= fun cond -> expr <* token "else"
       >>= fun b1 -> expr
       >>| fun b2 -> Ast.If (cond, b1, b2)
;;

(* Exercise 1 adds booleans and variables as further alternatives. *)
let atom expr = integer <|> bool <|> if_ expr <|> var <|> parens expr

(* Left-associative chain of [operand]s separated by [ops], which is how
   precedence levels are built: each level parses the level below it. *)
let level operand ops =
  let op =
    List.map ops ~f:(fun (symbol, binop) ->
      token symbol *> return (fun left right -> Ast.Binop (binop, left, right)))
    |> choice
  in
  let rec more left =
    lift2 (fun f right -> f left right) op operand >>= more <|> return left
  in
  operand >>= more
;;

let expr =
  fix (fun expr ->
    let product = level (atom expr) [ "*", Ast.Binop.Mul; "/", Div ] in
    let sum = level product [ "+", Ast.Binop.Add; "-", Sub ] in
    let cond = level sum [ "<", Ast.Binop.Lt; ">", Gt; "=", Eq ] in
    (* Exercise 2 adds a comparison level above [sum]. Exercise 3 and 4 add
       [if], [let] and [fun], which sit above every operator level. *)
    cond)
;;

let parse source =
  match parse_string ~consume:All (ws *> expr) source with
  | Ok ast -> Ok ast
  | Error message -> Or_error.error_string message
;;
