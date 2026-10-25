open! Core
module Ast = Ast
module Eval = Eval
module Parser = Parser
module Value = Value

let run ~show_ast env source =
  match Parser.parse source with
  | Error error ->
    print_s [%message "parse" (error : Error.t)];
    env
  | Ok phrase when show_ast ->
    print_s [%sexp (phrase : Ast.phrase)];
    env
  | Ok phrase ->
    (match Eval.eval env phrase with
     | Error error ->
       print_s [%message "runtime" (error : Error.t)];
       env
     | Ok (env, value) ->
       (match phrase with
        | Def { name; _ } ->
          print_endline [%string "val %{name} = %{Value.to_string value}"]
        | Expr _ -> print_endline (Value.to_string value));
       env)
;;

let repl ~show_ast =
  let rec loop env =
    match LNoise.linenoise "# " with
    | None -> ()
    | Some line when String.is_empty (String.strip line) -> loop env
    | Some line ->
      ignore (LNoise.history_add line : (unit, string) result);
      loop (run ~show_ast env line)
  in
  loop Value.Env.empty
;;

let command =
  Command.basic
    ~summary:"Evaluate minicaml expressions"
    ~readme:(fun () -> "With no expression, reads one expression per line from stdin.")
    (let%map_open.Command source =
       flag "-e" (optional string) ~doc:"EXPR expression to evaluate"
     and show_ast =
       flag "-ast" no_arg ~doc:" print the parsed AST instead of evaluating it"
     in
     fun () ->
       match source with
       | Some source -> ignore (run ~show_ast Value.Env.empty source : Value.Env.t)
       | None -> repl ~show_ast)
;;
