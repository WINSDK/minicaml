# Notes

How do you do recursion in such a simple lang:

```
let rec fib = ... # unlike ocaml, we don't yet implement args to a recursive bind

let rec fib = fun n -> ... # but we can assign a function to fib!

let rec fib = fun n -> if n <= 1 then 1 else (fib n - 1) # and we can refer to fib since the value is recursive
```
