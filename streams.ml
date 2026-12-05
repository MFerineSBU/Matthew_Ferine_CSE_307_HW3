(* CSE 307 -- Assignment III, Part 1: Lazy Streams in OCaml
   Name:
   SBU ID:

   Replace every stub with a working implementation. You may add helper
   functions and add the `rec` keyword wherever you need it, but do NOT
   rename, remove, or change the type of anything declared here.

   Compile and run (OCaml 4.14.x):  ocaml streams.ml *)

(* ------------------------------------------------------------------ *)
(* 1.1  The stream type and primitives                                *)
(* ------------------------------------------------------------------ *)

type 'a stream =
  | Empty
  | Cons of 'a * 'a stream Lazy.t

let head (s : 'a stream) : 'a =
  failwith "TODO"

let tail (s : 'a stream) : 'a stream =
  failwith "TODO"

let take (n : int) (s : 'a stream) : 'a list =
  failwith "TODO"

let drop (n : int) (s : 'a stream) : 'a stream =
  failwith "TODO"

(* ------------------------------------------------------------------ *)
(* 1.2  Higher-order stream combinators                               *)
(* ------------------------------------------------------------------ *)

let map (f : 'a -> 'b) (s : 'a stream) : 'b stream =
  failwith "TODO"

let filter (p : 'a -> bool) (s : 'a stream) : 'a stream =
  failwith "TODO"

let zip_with (f : 'a -> 'b -> 'c) (s1 : 'a stream) (s2 : 'b stream) : 'c stream =
  failwith "TODO"

let iterate (f : 'a -> 'a) (x : 'a) : 'a stream =
  failwith "TODO"

(* ------------------------------------------------------------------ *)
(* 1.3  Infinite stream constructions                                 *)
(* ------------------------------------------------------------------ *)

(* NOTE: naturals, fibs, and primes are values, not functions, so they are
   evaluated as soon as this file loads. Their stubs are therefore `Empty`
   rather than `failwith "TODO"` -- a failwith here would crash the whole
   file before anything else runs. *)

(* must use iterate *)
let naturals : int stream =
  Empty

(* must use iterate, with a partial application or closure over k *)
let powers_of (k : int) : int stream =
  failwith "TODO"

(* must use zip_with in a self-referential definition; must NOT use iterate *)
let fibs : int stream =
  Empty

(* sieve of Eratosthenes; must use filter; no hard-coded primes *)
let primes : int stream =
  Empty

(* ------------------------------------------------------------------ *)
(* 1.4  Test suite (ungraded; see Section 1.4 of the assignment)       *)
(* ------------------------------------------------------------------ *)

let () =
  (* TODO: your tests here *)
  ()