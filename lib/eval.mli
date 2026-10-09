open! Core

val eval : Value.Env.t -> Ast.t -> Value.t Or_error.t
