open! Core

type t =
  | Int of int
  | Bool of bool
  | Closure of
      { param : string
      ; body : Ast.t
      ; env : env
      }

(* Bindings hold a [ref] so that [Env.set_rec] can put a closure into the same
   environment that the closure captures. Nothing else mutates them. *)
and env = t ref Map.M(String).t [@@deriving sexp_of]

let to_string = function
  | Int i -> Int.to_string i
  | Bool b -> Bool.to_string b
  | Closure { param; _ } -> [%string "<fun %{param}>"]
;;

module Env = struct
  type t = env [@@deriving sexp_of]

  let empty : t = Map.empty (module String)
  let find t name = Map.find t name |> Option.map ~f:( ! )
  let set t name value = Map.set t ~key:name ~data:(ref value)

  let set_rec t name ~param ~body =
    let cell = ref (Int 0) in
    let t = Map.set t ~key:name ~data:cell in
    cell := Closure { param; body; env = t };
    t
  ;;
end
