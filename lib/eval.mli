open! Core

(* Returns the env for the next phrase, and the value to print. *)
val eval : Value.Env.t -> Ast.phrase -> (Value.Env.t * Value.t) Or_error.t
