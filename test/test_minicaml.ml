open! Core
open Minicaml

let show source =
  match Parser.parse source with
  | Error error -> print_s [%message "parse error" ~_:(error : Error.t)]
  | Ok phrase ->
    print_s [%sexp (phrase : Ast.phrase)];
    (match Eval.eval Value.Env.empty phrase with
     | Ok (_, value) -> print_endline (Value.to_string value)
     | Error error -> print_s [%message "runtime error" ~_:(error : Error.t)])
;;

let%expect_test "integer literal" =
  show "42";
  [%expect
    {|
    (Expr (Int 42))
    42
    |}]
;;

let%expect_test "multiplication binds tighter than addition" =
  show "1 + 2 * 3";
  [%expect
    {|
    (Expr (Binop Add (Int 1) (Binop Mul (Int 2) (Int 3))))
    7
    |}]
;;

let%expect_test "subtraction is left associative" =
  show "10 - 3 - 2";
  [%expect
    {|
    (Expr (Binop Sub (Binop Sub (Int 10) (Int 3)) (Int 2)))
    5
    |}]
;;

let%expect_test "parentheses override precedence" =
  show "(1 + 2) * 3";
  [%expect
    {|
    (Expr (Binop Mul (Binop Add (Int 1) (Int 2)) (Int 3)))
    9
    |}]
;;

let%expect_test "division by zero is a runtime error" =
  show "1 / 0";
  [%expect
    {|
    (Expr (Binop Div (Int 1) (Int 0)))
    ("runtime error" "division by zero")
    |}]
;;

let%expect_test "exercise 1: variables" =
  show "x";
  [%expect
    {|
    (Expr (Var x))
    ("runtime error" "variable x is unset")
    |}]
;;

let%expect_test "exercise 3: conditionals" =
  show "if 1 < 2 then 3 else 4";
  [%expect
    {|
    (Expr (If (Binop Lt (Int 1) (Int 2)) (Int 3) (Int 4)))
    3
    |}]
;;

let%expect_test "exercise 4: let" =
  show "let x = 2 in x * x";
  [%expect
    {|
    (Expr
     (Let (name x) (is_rec false) (bound (Int 2))
      (body (Binop Mul (Var x) (Var x)))))
    4
    |}];
  show "let rec x = 2 in x * x";
  [%expect
    {|
    (Expr
     (Let (name x) (is_rec true) (bound (Int 2))
      (body (Binop Mul (Var x) (Var x)))))
    ("runtime error" "recursive values must bind functions")
    |}]
;;

let%expect_test "exercise 5: functions" =
  show "(fun x -> x + 1) 41";
  [%expect
    {|
    (Expr (App (Fun (param x) (body (Binop Add (Var x) (Int 1)))) (Int 41)))
    42
    |}]
;;

let%expect_test "exercise 5: a closure uses the env it was defined in, not the caller's" =
  show "let x = 1 in let f = fun y -> x + y in let x = 100 in f 0";
  [%expect
    {|
    (Expr
     (Let (name x) (is_rec false) (bound (Int 1))
      (body
       (Let (name f) (is_rec false)
        (bound (Fun (param y) (body (Binop Add (Var x) (Var y)))))
        (body
         (Let (name x) (is_rec false) (bound (Int 100))
          (body (App (Var f) (Int 0)))))))))
    1
    |}]
;;

let%expect_test "exercise 5: multi arguments application" =
  show "let f = (fun a -> fun b -> a * b) in f 10 20";
  [%expect
    {|
    (Expr
     (Let (name f) (is_rec false)
      (bound
       (Fun (param a) (body (Fun (param b) (body (Binop Mul (Var a) (Var b)))))))
      (body (App (App (Var f) (Int 10)) (Int 20)))))
    200
    |}]
;;

let%expect_test "exercise 6: recursion" =
  show "let rec f = fun n -> if n < 2 then 1 else n * f (n - 1) in f 5";
  [%expect
    {|
    (Expr
     (Let (name f) (is_rec true)
      (bound
       (Fun (param n)
        (body
         (If (Binop Lt (Var n) (Int 2)) (Int 1)
          (Binop Mul (Var n) (App (Var f) (Binop Sub (Var n) (Int 1))))))))
      (body (App (Var f) (Int 5)))))
    120
    |}]
;;

let session lines =
  ignore (List.fold lines ~init:Value.Env.empty ~f:(run ~show_ast:false) : Value.Env.t)
;;

let%expect_test "top-level definitions persist across phrases" =
  session
    [ "let x = 1"
    ; "let f = fun y -> x + y"
    ; "let x = 100"
    ; "f 0"
    ; "let rec fact = fun n -> if n < 2 then 1 else n * fact (n - 1)"
    ; "fact 5"
    ];
  [%expect
    {|
    val x = 1
    val f = <fun y>
    val x = 100
    1
    val fact = <fun n>
    120
    |}]
;;

let%expect_test "a let ... in at top level is an expression and defines nothing" =
  session [ "let y = 2 in y"; "y" ];
  [%expect
    {|
    2
    (runtime (error "variable y is unset"))
    |}]
;;

let%expect_test "a definition cannot appear inside an expression" =
  session [ "1 + let x = 2"; "let rec x = 2" ];
  [%expect
    {|
    (parse (error "character 13: expected 'in', found end of input"))
    (runtime (error "recursive values must bind functions"))
    |}]
;;

let%expect_test "<= and >= are single operators" =
  session [ "1 <= 2"; "2 >= 3"; "2 <= 2"; "3 >= 3"; "1 < 2"; "2 > 1" ];
  [%expect
    {|
    true
    false
    true
    true
    true
    true
    |}]
;;

let%expect_test "recursion calls itself with a different argument" =
  session
    [ "let rec fib = fun n -> if n <= 1 then n else fib (n - 1) + fib (n - 2)"
    ; "fib 10"
    ; "let rec fact = fun n -> if n <= 1 then 1 else n * fact (n - 1)"
    ; "fact 5"
    ];
  [%expect
    {|
    val fib = <fun n>
    55
    val fact = <fun n>
    120
    |}]
;;
