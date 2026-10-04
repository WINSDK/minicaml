open! Core

module Ast = Ast
module Eval = Eval
module Parser = Parser
module Value = Value

(* Parses and evaluates one expression, or returns the first error. *)
val run : string -> Value.t Or_error.t
val command : Command.t
