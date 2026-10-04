open! Core
open Minicaml

let show source =
  match Parser.parse source with
  | Error error -> print_s [%message "parse error" ~_:(error : Error.t)]
  | Ok ast ->
    print_s [%sexp (ast : Ast.t)];
    (match Eval.eval ast with
     | Ok value -> print_endline (Value.to_string value)
     | Error error -> print_s [%message "runtime error" ~_:(error : Error.t)])
;;

let%expect_test "integer literal" =
  show "42";
  [%expect
    {|
    (Int 42)
    42
    |}]
;;

let%expect_test "multiplication binds tighter than addition" =
  show "1 + 2 * 3";
  [%expect
    {|
    (Binop Add (Int 1) (Binop Mul (Int 2) (Int 3)))
    7
    |}]
;;

let%expect_test "subtraction is left associative" =
  show "10 - 3 - 2";
  [%expect
    {|
    (Binop Sub (Binop Sub (Int 10) (Int 3)) (Int 2))
    5
    |}]
;;

let%expect_test "parentheses override precedence" =
  show "(1 + 2) * 3";
  [%expect
    {|
    (Binop Mul (Binop Add (Int 1) (Int 2)) (Int 3))
    9
    |}]
;;

let%expect_test "division by zero is a runtime error" =
  show "1 / 0";
  [%expect
    {|
    (Binop Div (Int 1) (Int 0))
    ("runtime error" "division by zero")
    |}]
;;

(* The exercises in README turn each of these into real output. Update the
   expectation as you go: [dune promote] writes it for you. *)
let%expect_test "exercise 1: variables" =
  show "x";
  [%expect
    {|
    (Var x)
    ("runtime error" "variable x is unset")
    |}]
;;

let%expect_test "exercise 3: conditionals" =
  show "if 1 < 2 then 3 else 4";
  [%expect {|
    (If (Binop Lt (Int 1) (Int 2)) (Int 3) (Int 4))
    3
    |}]
;;

let%expect_test "exercise 4: let" =
  show "let x = 2 in x * x";
  [%expect {| ("parse error" "character 4: expected end of input, found \"x\"") |}]
;;

let%expect_test "exercise 5: functions" =
  show "(fun x -> x + 1) 41";
  [%expect {| ("parse error" "character 5: expected ')', found \"x\"") |}]
;;

let%expect_test "exercise 6: recursion" =
  show "let rec f = fun n -> if n < 2 then 1 else n * f (n - 1) in f 5";
  [%expect {| ("parse error" "character 4: expected end of input, found \"rec\"") |}]
;;
