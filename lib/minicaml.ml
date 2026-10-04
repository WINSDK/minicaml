open! Core
module Ast = Ast
module Eval = Eval
module Parser = Parser
module Value = Value

let run source = Or_error.bind (Parser.parse source) ~f:Eval.eval

let print ~show_ast source =
  match Parser.parse source with
  | Error error -> print_s [%message "parse" (error : Error.t)]
  | Ok ast when show_ast -> print_s [%sexp (ast : Ast.t)]
  | Ok ast ->
    (match Eval.eval ast with
     | Ok value -> print_endline (Value.to_string value)
     | Error error -> print_s [%message "runtime" (error : Error.t)])
;;

let repl ~show_ast =
  let rec loop () =
    printf "# ";
    Out_channel.flush stdout;
    match In_channel.input_line In_channel.stdin with
    | None -> ()
    | Some line ->
      if not (String.is_empty (String.strip line)) then print ~show_ast line;
      loop ()
  in
  loop ()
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
       | Some source -> print ~show_ast source
       | None -> repl ~show_ast)
;;
