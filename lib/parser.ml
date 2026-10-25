open! Core
open Angstrom

let ws = skip_while Char.is_whitespace

(* Angstrom reports whichever alternative failed last, which is almost never
   the useful one: a failure three characters into an [if] is overwritten when
   the enclosing choice goes on to try [var] and [parens] and they fail at the
   start. Remember the failure that reached furthest into the input, and
   report that one. [parse] resets it, and it is never read during a parse. *)
let furthest = ref None

let expected_at offset what =
  (match !furthest with
   | Some (previous, _) when previous >= offset -> ()
   | _ -> furthest := Some (offset, what));
  fail what
;;

let expected what = pos >>= fun offset -> expected_at offset what

(* Wraps a parser the grammar has already committed to: once [if] and its
   condition are parsed, [then] is the only thing that can follow, so failing
   there is a real error and not a hint to try something else. Only these
   committed points and [atom] record an expectation. *)
let must p what = p <|> expected what
let must_s p s = must (p s) ("'" ^ s ^ "'")

(* Every parser below consumes the whitespace that follows it, so each one may
   assume it starts on a real character. *)
let lexeme p = p <* ws
let token s = lexeme (string s)
let parens p = token "(" *> p <* must_s token ")"

let integer =
  pos
  >>= fun offset ->
  lexeme (take_while1 Char.is_digit)
  >>= fun digits ->
  match Int.of_string_opt digits with
  | Some i -> return (Ast.Int i)
  | None -> expected_at offset "an integer that fits in a machine word"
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

let keywords =
  Set.of_list
    (module String)
    [ "if"; "then"; "else"; "true"; "false"; "let"; "rec"; "in"; "fun" ]
;;

(* A keyword matches only a whole word, so [truest] stays a variable, and a
   keyword is never a variable. [token] remains for symbols, which need no
   such boundary. *)
let keyword k = word >>= fun w -> if String.equal w k then return () else fail k

let bool =
  keyword "true" *> return (Ast.Bool true) <|> keyword "false" *> return (Ast.Bool false)
;;

let var_name =
  word
  >>= fun name ->
  if Set.mem keywords name then fail [%string "%{name} is a keyword"] else return name
;;

let var = var_name >>| fun name -> Ast.Var name

let if_ expr =
  lift3
    (fun cond then_ else_ -> Ast.If (cond, then_, else_))
    (keyword "if" *> expr)
    (must_s keyword "then" *> expr)
    (must_s keyword "else" *> expr)
;;

(* [let [rec] name = bound], shared by [let ... in] and a top-level [Def]. *)
let binding expr =
  lift3
    (fun is_rec name bound -> is_rec, name, bound)
    (keyword "let" *> (keyword "rec" *> return true <|> return false))
    (must var_name "a variable name")
    (must_s token "=" *> expr)
;;

let let_ expr =
  lift2
    (fun (is_rec, name, bound) body -> Ast.Let { name; is_rec; bound; body })
    (binding expr)
    (must_s keyword "in" *> expr)
;;

let fun_ expr =
  lift2
    (fun param body -> Ast.Fun { param; body })
    (keyword "fun" *> must var_name "a parameter name")
    (must_s token "->" *> expr)
;;

(* Parser combinators can't handle left recursion. Must consume one character before parsing *)

let atom expr =
  integer <|> bool <|> if_ expr <|> let_ expr <|> fun_ expr <|> var <|> parens expr
;;

let app operand =
  let rec more (left : Ast.t) =
    operand >>= (fun right -> more (Ast.App (left, right))) <|> return left
  in
  must operand "an expression" >>= more
;;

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

let expr =
  fix (fun expr ->
    atom expr
    |> app
    |> level [ "*", Ast.Binop.Mul; "/", Div ]
    |> level [ "+", Add; "-", Sub ]
    |> level [ "<=", Lte; ">=", Gte; "<", Lt; ">", Gt; "=", Eq ])
;;

let found source offset =
  let rest = String.subo source ~pos:(Int.min offset (String.length source)) in
  match String.take_while (String.lstrip rest) ~f:(Fn.non Char.is_whitespace) with
  | "" -> "end of input"
  | text -> [%string {|"%{text}"|}]
;;

let phrase =
  let def =
    binding expr >>| fun (is_rec, name, bound) -> Ast.Def { name; is_rec; bound }
  in
  expr >>| (fun ast -> Ast.Expr ast) <|> def
;;

let parse source =
  furthest := None;
  match
    parse_string ~consume:Prefix (ws *> phrase <* must end_of_input "end of input") source
  with
  | Ok ast -> Ok ast
  | Error message ->
    (match !furthest with
     | None -> Or_error.error_string message
     | Some (offset, what) ->
       Or_error.error_string
         [%string
           "character %{offset#Int}: expected %{what}, found %{found source offset}"])
;;
