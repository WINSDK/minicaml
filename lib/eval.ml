open! Core

exception Error of string

let error format = Printf.ksprintf (fun message -> raise (Error message)) format
let todo what = raise (Error [%string "TODO %{what}"])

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
  | Gt -> Bool (compare left right > 0)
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
  | Let _ -> todo "exercise 4: let and let rec, with Value.Env.set and set_rec"
  | Fun _ -> todo "exercise 5: a closure that captures env"
  | App _ -> todo "exercise 5: apply a closure to an argument"
;;

let eval ast =
  match go Value.Env.empty ast with
  | value -> Ok value
  | exception Error message -> Or_error.error_string message
;;
