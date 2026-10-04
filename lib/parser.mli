open! Core

(* Turns source text into an [Ast.t]. Today it understands integer arithmetic
   only; see the exercises in README. *)
val parse : string -> Ast.t Or_error.t
