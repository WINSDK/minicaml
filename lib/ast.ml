open! Core

(* The whole language. Every exercise is a matter of teaching [Parser] and
   [Eval] about one more of these constructors. *)

module Binop = struct
  type t =
    | Add
    | Sub
    | Mul
    | Div
    | Eq
    | Lt
    | Lte
    | Gt
    | Gte
  [@@deriving sexp_of]

  let to_string = function
    | Add -> "+"
    | Sub -> "-"
    | Mul -> "*"
    | Div -> "/"
    | Eq -> "="
    | Lt -> "<"
    | Lte -> "<="
    | Gt -> ">"
    | Gte -> ">="
  ;;
end

type t =
  | Int of int
  | Bool of bool
  | Var of string
  | Binop of Binop.t * t * t
  | If of t * t * t
  | Let of
      { name : string
      ; is_rec : bool
      ; bound : t
      ; body : t
      }
  | Fun of
      { param : string
      ; body : t
      }
  | App of t * t
[@@deriving sexp_of]

type phrase =
  | Def of
      { name : string
      ; is_rec : bool
      ; bound : t
      }
  | Expr of t
[@@deriving sexp_of]
