(* CSE 307 -- Assignment III, Part 2: Monadic Programming in OCaml
   Name:
   SBU ID:

   Replace every stub with a working implementation. You may add helper
   functions and add the `rec` keyword wherever you need it, but do NOT
   rename, remove, or change the type of anything declared here.

   Compile and run (OCaml 4.14.x):  ocaml monads.ml *)

(* ------------------------------------------------------------------ *)
(* 2.1  The option monad                                              *)
(* ------------------------------------------------------------------ *)

let return_opt (x : 'a) : 'a option =
  failwith "TODO"

let bind_opt (m : 'a option) (f : 'a -> 'b option) : 'b option =
  failwith "TODO"

let ( let* ) = bind_opt

let safe_lookup (k : 'k) (env : ('k * 'v) list) : 'v option =
  failwith "TODO"

(* must use let*, not nested match *)
let chain_lookups (key : string)
                  (env1 : (string * string) list)
                  (env2 : (string * int) list) : int option =
  failwith "TODO"

(* Monad laws for the option monad.
   For EACH of the three laws (left identity, right identity, associativity):
     - restate the law in a comment,
     - instantiate it with concrete values of your choice, and
     - verify it with assert.
   See Section 2.1 of the assignment for the expected format. *)

(* TODO: left identity *)

(* TODO: right identity *)

(* TODO: associativity *)

(* ------------------------------------------------------------------ *)
(* 2.2  The result monad                                              *)
(* ------------------------------------------------------------------ *)

let return_res (x : 'a) : ('a, string) result =
  failwith "TODO"

let bind_res (m : ('a, string) result)
             (f : 'a -> ('b, string) result) : ('b, string) result =
  failwith "TODO"

let ( let** ) = bind_res

(* Error "negative input" for x < 0 *)
let safe_sqrt (x : float) : (float, string) result =
  failwith "TODO"

(* Error "non-positive input" for x <= 0 *)
let safe_log (x : float) : (float, string) result =
  failwith "TODO"

(* ------------------------------------------------------------------ *)
(* 2.3  A monadic expression evaluator                                *)
(* ------------------------------------------------------------------ *)

type expr =
  | Num  of float
  | Var  of string
  | Add  of expr * expr
  | Sub  of expr * expr
  | Mul  of expr * expr
  | Div  of expr * expr
  | Neg  of expr
  | Sqrt of expr
  | Log  of expr
  | Let  of string * expr * expr   (* let x = e1 in e2 *)

type env = (string * float) list

(* every monadic step must use let**, not nested match *)
let eval (env : env) (e : expr) : (float, string) result =
  failwith "TODO"

(* Required test cases *)

(* Test 1: let x = 9.0 in sqrt(x) + log(x) / x *)
let expr1 = Let ("x", Num 9.0,
              Add (Sqrt (Var "x"),
                   Div (Log (Var "x"), Var "x")))
(* Expected: Ok (3.0 + log(9.0) /. 9.0) ~ Ok 3.244 *)

(* Test 2: division by zero *)
let expr2 = Div (Num 1.0, Sub (Num 3.0, Num 3.0))
(* Expected: Error "..." *)

(* Test 3: unbound variable *)
let expr3 = Add (Var "x", Num 1.0)
(* Expected: Error "Unbound variable: x" *)

(* Test 4: nested let *)
let expr4 = Let ("a", Num 16.0,
              Let ("b", Sqrt (Var "a"),
                   Mul (Var "a", Var "b")))
(* Expected: Ok 64.0 *)

let () =
  (* TODO: evaluate expr1 .. expr4 in the empty environment and print/verify
     the results *)
  ()