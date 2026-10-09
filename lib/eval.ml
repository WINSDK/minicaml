open! Core

    (* let env = *)
    (*   match is_rec, bound with *)
    (*   | false, _ -> Value.Env.set env name (go env bound) *)
    (*   | true, Fun { param; body = fun_body } -> *)
    (*     Value.Env.set_rec env name ~param ~body:fun_body *)
    (*   | true, _ -> error "let rec must bind a function" *)
    (* in *)

exception Error of string

let error format = Printf.ksprintf (fun message -> raise (Error message)) format
(* let todo what = raise (Error [%string "TODO %{what}"]) *)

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
  | Let { name; is_rec; bound; body } ->
    let env =
      if is_rec then
        match bound with
        | Fun { param; body = fun_body } ->
          Value.Env.set_rec env name ~param ~body:fun_body
        | _ -> error "recursive values must bind functions"
      else
        Value.Env.set env name (go env bound)
    in
    go env body
  | Fun { param; body } -> Closure { param; body; env }
  | App (a, b) ->
      let a_v, b_v = go env a, go env b in
      match a_v with
      | Closure { param; body; env } ->
          let env = Value.Env.set env param b_v in
          go env body
      | _ -> error "can only apply arguments to a closure"
;;

let eval ast =
  match go Value.Env.empty ast with
  | value -> Ok value
  | exception Error message -> Or_error.error_string message
;;
