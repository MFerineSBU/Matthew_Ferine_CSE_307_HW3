(* CSE 307 -- Assignment III, Part 2: Monadic Programming in OCaml
   Name: Matthew Ferine 
   SBU ID: 116961912

   Replace every stub with a working implementation. You may add helper
   functions and add the `rec` keyword wherever you need it, but do NOT
   rename, remove, or change the type of anything declared here.

   Compile and run (OCaml 4.14.x):  ocaml monads.ml *)

(* ------------------------------------------------------------------ *)
(* 2.1  The option monad                                              *)
(* ------------------------------------------------------------------ *)

let return_opt (x : 'a) : 'a option =
  Some x (*Return some x*)

let bind_opt (m : 'a option) (f : 'a -> 'b option) : 'b option = match m with 
  |None -> None (*If none return none*)
  |Some x -> f x  (*If some x, apply f on some x*)


let ( let* ) = bind_opt

let rec safe_lookup (k : 'k) (env : ('k * 'v) list) : 'v option = match env with 
  |[] -> None (*If nothing to look up, return None*)
  |(k_check, v):: tail -> if k = k_check then Some v else safe_lookup k tail (*Look for the key with k_check, if k is k_check, return value, else recursively call to keep looking *)
  

(* must use let*, not nested match *)
let chain_lookups (key : string)
                  (env1 : (string * string) list)
                  (env2 : (string * int) list) : int option = 
                  let* intermediate = safe_lookup key env1 in (*Search for intermediate key*)
                  let* value = safe_lookup intermediate env2 in (*Search for intermediate key in env2*)
                  return_opt value (*If found, return the value of the key*)


(* Monad laws for the option monad.
   For EACH of the three laws (left identity, right identity, associativity):
     - restate the law in a comment,
     - instantiate it with concrete values of your choice, and
     - verify it with assert.
   See Section 2.1 of the assignment for the expected format. *)

(* Left identity: bind_opt (return_opt x) f = f x -> Wrapping x and immediately unwrapping it is the same as just calling x*)
let f x = if x > 0 then Some (x * 2) else None
let () =
  assert (bind_opt (return_opt 5) f = f 5); (* Some 10 = Some 10 *)
  assert (bind_opt (return_opt (-3)) f = f (-3)) (* None = None *)

(* Right identity: bind_opt m return_opt = m -> Binding m to return (which just rewraps) gives you back m*)
let m = Some 12
let () = 
  assert(bind_opt (m) return_opt = m ); (*m stays the same as Some 12*)
  assert(bind_opt (None) return_opt = None) (*None stays as None*)

(* Associativity: bind_opt (bind_opt m f) g = bind_opt m (fun x -> bind_opt (f x) g) 
-> Chaining does not depend on how it is parenthesized*)

let g x = if x < 200 then Some (x + 5) else None

let () = 
  assert(bind_opt ((bind_opt (Some 7) f ) : int option) g  = bind_opt(Some 7) (fun x -> bind_opt (f x) g)) (*Some 19 = Some 19, different grouping on each side, same steps*)

(* ------------------------------------------------------------------ *)
(* 2.2  The result monad                                              *)
(* ------------------------------------------------------------------ *)

let return_res (x : 'a) : ('a, string) result = 
  Ok x (*Wrap in success and return value*)
let bind_res (m : ('a, string) result)
             (f : 'a -> ('b, string) result) : ('b, string) result = match m with 
             | Ok x -> f x (*If wrapped in success, apply f*)
             | Error e -> Error e (*Catch errors otherwise and return an error*)

let ( let** ) = bind_res

(* Error "negative input" for x < 0 *)
let safe_sqrt (x : float) : (float, string) result = 
  if x < 0.0 then Error "negative input" else Ok(x ** 0.5) (*If less than 0, error, otherwise compute and wrap in success*)
(* Error "non-positive input" for x <= 0 *)
let safe_log (x : float) : (float, string) result =
  if x <= 0.0 then Error "non-positive input" else Ok(log x) (*If less than or equal to 0, error, otherwise compute and wrap in success*)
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
let rec eval (env : env) (e : expr) : (float, string) result = match e with 
  | Num n -> Ok n (*Return n as the num if successful*)
  | Var x -> Option.to_result (List.assoc_opt x env) ~none: ("Unbound variable: " ^ x) (*Convert to a result value, look up using assoc_opt, if none return error*)
  | Add (exp1, exp2) -> let** op1 = eval env exp1 in (*Evaluate left operand*)
      let** op2 = eval env exp2 in (*Evaluate right operand*)
      return_res(op1 +. op2) (*Add the operands*)
  | Sub (exp1, exp2) -> let** op1 = eval env exp1 in  (*Evaluate left operand*)
      let** op2 = eval env exp2 in  (*Evaluate right operand*)
      return_res(op1 -. op2) (*Subtract the operands*)
  | Mul (exp1, exp2) -> let** op1 = eval env exp1 in (*Evaluate left operand*)
      let** op2 = eval env exp2 in (*Evaluate right operand*)
      return_res(op1 *. op2) (*Multiply the operands*)
  | Div (exp1, exp2) -> let** op1 = eval env exp1 in (*Evaluate left operand*)
      let** op2 = eval env exp2 in (*Evaluate right operand*)
      if op2 = 0.0 then Error "Cannot divide by 0" (*Check if division by 0*)
      else return_res(op1 /. op2) (*If not divide the operands*)
  | Neg ex -> let** op = eval env ex in return_res(-. op) (*Evaluate number and return result of negating it*)
  | Sqrt ex -> let** op = eval env ex in safe_sqrt op (*Evaluate number and squareroot it using safe_sqrt*)
  | Log ex -> let** op = eval env ex in safe_log op (*Evaluate number and apply logarithm to it using safe_log*)
  | Let (x, exp1, exp2) -> let** op1 = eval env exp1 in (*Evaluate expression 1*) 
      eval((x, op1) :: env) exp2 (*Bind op1 to x in the environment via cons, then evaluate expr2*)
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
    assert (eval [] expr1 = Ok (3.0 +. log(9.0) /. 9.0));
    assert (eval [] expr2 = Error "Cannot divide by 0");
    assert (eval [] expr3 = Error "Unbound variable: x");
    assert (eval [] expr4 = Ok 64.0);
  