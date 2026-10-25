open! Core

exception Error of string

let error format = Printf.ksprintf (fun message -> raise (Error message)) format

let int = function
  | Value.Int i -> i
  | value -> error "expected an int, got %s" (Value.to_string value)
;;

let bool = function
  | Value.Bool b -> b
  | value -> error "expected a bool, got %s" (Value.to_string value)
;;

let compare (left : Value.t) (right : Value.t) =
  match left, right with
  | Int a, Int b -> Int.compare a b
  | Bool a, Bool b -> Bool.compare a b
  | (Int _ | Bool _), (Int _ | Bool _) -> error "can't compare a bool with an int"
  | Closure _, _ | _, Closure _ -> error "can't compare functions"
;;

let binop (op : Ast.Binop.t) left right =
  match op with
  | Add -> Value.Int (int left + int right)
  | Sub -> Int (int left - int right)
  | Mul -> Int (int left * int right)
  | Div ->
    (match int right with
     | 0 -> error "division by zero"
     | right -> Int (int left / right))
  | Lt -> Bool (compare left right < 0)
  | Lte -> Bool (compare left right <= 0)
  | Gt -> Bool (compare left right > 0)
  | Gte -> Bool (compare left right >= 0)
  | Eq -> Bool (compare left right = 0)
;;

let rec go env (ast : Ast.t) =
  match ast with
  | Int i -> Value.Int i
  | Binop (op, left, right) -> binop op (go env left) (go env right)
  | Bool v -> Value.Bool v
  | Var var ->
    (match Value.Env.find env var with
     | Some value -> value
     | None -> error "variable %s is unset" var)
  | If (cond, then_, else_) -> if bool (go env cond) then go env then_ else go env else_
  | Let { name; is_rec; bound; body } -> go (bind env ~name ~is_rec bound) body
  | Fun { param; body } -> Closure { param; body; env }
  | App (a, b) ->
    let a_v, b_v = go env a, go env b in
    (match a_v with
     | Closure { param; body; env } ->
       let env = Value.Env.set env param b_v in
       go env body
     | _ -> error "can only apply arguments to a closure")

and bind env ~name ~is_rec bound =
  if is_rec
  then (
    match bound with
    | Ast.Fun { param; body } -> Value.Env.set_rec env name ~param ~body
    | _ -> error "recursive values must bind functions")
  else Value.Env.set env name (go env bound)
;;

let eval env (phrase : Ast.phrase) =
  let run () =
    match phrase with
    | Expr ast -> env, go env ast
    | Def { name; is_rec; bound } ->
      let env = bind env ~name ~is_rec bound in
      env, Option.value_exn (Value.Env.find env name)
  in
  match run () with
  | result -> Ok result
  | exception Error message -> Or_error.error_string message
;;
