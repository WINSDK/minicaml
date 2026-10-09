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
  [%expect
    {|
    (If (Binop Lt (Int 1) (Int 2)) (Int 3) (Int 4))
    3
    |}]
;;

let%expect_test "exercise 4: let" =
  show "let x = 2 in x * x";
  [%expect
    {|
    (Let (name x) (is_rec false) (bound (Int 2))
     (scope (Bound (Binop Mul (Var x) (Var x)))))
    4
    |}];
  show "let x = 2;;";
  [%expect
    {|
    (Let (name x) (is_rec false) (bound (Int 2)) (scope Top))
    ("runtime error" TODO)
    |}];
  show "let rec x = 2 in x * x";
  [%expect
    {|
    (Let (name x) (is_rec true) (bound (Int 2))
     (scope (Bound (Binop Mul (Var x) (Var x)))))
    ("runtime error" "recursive values must bind functions")
    |}]
;;

let%expect_test "exercise 5: functions" =
  show "(fun x -> x + 1) 41";
  [%expect
    {|
    (App (Fun (param x) (body (Binop Add (Var x) (Int 1)))) (Int 41))
    42
    |}]
;;

let%expect_test "exercise 5: a closure uses the env it was defined in, not the caller's" =
  show "let x = 1 in let f = fun y -> x + y in let x = 100 in f 0";
  [%expect
    {|
    (Let (name x) (is_rec false) (bound (Int 1))
     (scope
      (Bound
       (Let (name f) (is_rec false)
        (bound (Fun (param y) (body (Binop Add (Var x) (Var y)))))
        (scope
         (Bound
          (Let (name x) (is_rec false) (bound (Int 100))
           (scope (Bound (App (Var f) (Int 0)))))))))))
    1
    |}]
;;

let%expect_test "exercise 5: multi arguments application" =
  show "let f = (fun a -> fun b -> a * b) in f 10 20";
  [%expect
    {|
    (Let (name f) (is_rec false)
     (bound
      (Fun (param a) (body (Fun (param b) (body (Binop Mul (Var a) (Var b)))))))
     (scope (Bound (App (App (Var f) (Int 10)) (Int 20)))))
    200
    |}]
;;

let%expect_test "exercise 6: recursion" =
  show "let rec f = fun n -> if n < 2 then 1 else n * f (n - 1) in f 5";
  [%expect
    {|
    (Let (name f) (is_rec true)
     (bound
      (Fun (param n)
       (body
        (If (Binop Lt (Var n) (Int 2)) (Int 1)
         (Binop Mul (Var n) (App (Var f) (Binop Sub (Var n) (Int 1))))))))
     (scope (Bound (App (Var f) (Int 5)))))
    120
    |}]
;;
