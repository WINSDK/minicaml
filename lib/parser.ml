open! Core
open Angstrom

let ws = skip_while Char.is_whitespace

(* Every parser below consumes the whitespace that follows it, so each one may
   assume it starts on a real character. *)
let lexeme p = p <* ws
let token s = lexeme (string s)
let parens p = token "(" *> p <* token ")"

let integer =
  lexeme (take_while1 Char.is_digit)
  >>= fun digits ->
  match Int.of_string_opt digits with
  | Some i -> return (Ast.Int i)
  | None -> fail [%string "integer literal out of range: %{digits}"]
;;

(* Must start with a letter, so a too-large integer literal cannot fall
   through [integer] and come back as a variable name. *)
let word =
  lexeme
    (lift2
       (fun first rest -> String.of_char first ^ rest)
       (satisfy Char.is_alpha)
       (take_while Char.is_alphanum))
;;

let keywords = Set.of_list (module String) [ "if"; "then"; "else"; "true"; "false" ]

(* A keyword matches only a whole word, so [truest] stays a variable, and a
   keyword is never a variable. [token] remains for symbols, which need no
   such boundary. *)
let keyword k =
  word >>= fun w -> if String.equal w k then return () else fail [%string "expected %{k}"]
;;

let bool =
  keyword "true" *> return (Ast.Bool true) <|> keyword "false" *> return (Ast.Bool false)
;;

let var =
  word
  >>= fun name ->
  if Set.mem keywords name
  then fail [%string "%{name} is a keyword"]
  else return (Ast.Var name)
;;

let if_ expr =
  lift3
    (fun cond then_ else_ -> Ast.If (cond, then_, else_))
    (keyword "if" *> expr)
    (keyword "then" *> expr)
    (keyword "else" *> expr)
;;

(* Exercise 1 adds booleans and variables as further alternatives. *)
let atom expr = integer <|> bool <|> if_ expr <|> var <|> parens expr

(* Left-associative chain of [operand]s separated by [ops], which is how
   precedence levels are built: each level parses the level below it. *)
let level ops operand =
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

(* Tightest level first: each [level] parses the one above it as its operand.
   Exercises 4 and 5 add [let] and [fun], which sit above every operator
   level. *)
let expr =
  fix (fun expr ->
    atom expr
    |> level [ "*", Ast.Binop.Mul; "/", Div ]
    |> level [ "+", Add; "-", Sub ]
    |> level [ "<", Lt; ">", Gt; "=", Eq ])
;;

let parse source =
  match parse_string ~consume:All (ws *> expr) source with
  | Ok ast -> Ok ast
  | Error message -> Or_error.error_string message
;;
