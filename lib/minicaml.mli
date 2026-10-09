open! Core
module Ast = Ast
module Eval = Eval
module Parser = Parser
module Value = Value

(* Parses and evaluates one REPL line in [env], prints the result, and returns
   the env for the next line. *)
val run : show_ast:bool -> Value.Env.t -> string -> Value.Env.t
val command : Command.t
