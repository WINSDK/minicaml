open! Core

(* Evaluates in the empty environment. Today it understands integer arithmetic
   only; see the exercises in README. *)
val eval : Ast.t -> Value.t Or_error.t
