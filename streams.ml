(* CSE 307 -- Assignment III, Part 1: Lazy Streams in OCaml
   Name: Matthew Ferine
   SBU ID: 116961912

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

let head (s : 'a stream) : 'a = match s with 
  | Cons (x, _) -> x (*Take the first element*)
  | Empty -> failwith "head of empty stream" (*Fail with this message*)

let tail (s : 'a stream) : 'a stream = match s with 
  | Cons (_, t) -> Lazy.force t  (*Ignore head and return resulting stream from t*)
  | Empty -> failwith "tail of empty stream" (*Fail with this message if it is empty*)

let rec take (n : int) (s : 'a stream) : 'a list =
  if n = 0 then [] else match s with  
  | Empty -> [](*Return all if stream has fewer elements than n *)
  | Cons (x,t) -> x :: take (n-1) (Lazy.force t) (*Keep x, force tail, and recurse using n-1 elements*)

let rec drop (n : int) (s : 'a stream) : 'a stream = 
  if n <= 0  then s else match s with (*If there's nothing else to drop, return s*)
  | Empty -> Empty (*Stream empty after before all n elements dropped*)
  | Cons (_,t) -> drop (n-1) (Lazy.force t) (*Drop head, force tail, drop n-1 more elements*)

(* ------------------------------------------------------------------ *)
(* 1.2  Higher-order stream combinators                               *)
(* ------------------------------------------------------------------ *)

let rec map (f : 'a -> 'b) (s : 'a stream) : 'b stream = match s with 
  | Empty -> Empty (*If nothing to map, empty*)
  | Cons(h, t) -> Cons(f h, lazy (map f (Lazy.force t))) (*Apply f to the head, map the rest lazily once the tail is forced*)

let rec filter (p : 'a -> bool) (s : 'a stream) : 'a stream = match s with 
  | Empty -> Empty (*If nothing to filter, empty*)
  | Cons(h,t)->if p h then Cons(h, lazy(filter p (Lazy.force t))) else filter p (Lazy.force t) (*Check if the predicate is true for the head, if true keep h and filter the rest, just filter the rest if false*)

let rec zip_with (f : 'a -> 'b -> 'c) (s1 : 'a stream) (s2 : 'b stream) : 'c stream = match (s1, s2) with (*Check both streams, use tuple to do so*)
  | (Empty, _) | (_, Empty) -> Empty
  | Cons(x, ta), Cons(y, tb) -> Cons(f x y, lazy (zip_with f  (Lazy.force ta) (Lazy.force tb))) (*If both  have elements, combine the heads into one element via f and continue lazily zipping the rest of the two streams*)
let rec iterate (f : 'a -> 'a) (x : 'a) : 'a stream =
  Cons (x, lazy (iterate f(f x))) (*Using x as the head, lazily iterate using f and (f x) as args*)
(* ------------------------------------------------------------------ *)
(* 1.3  Infinite stream constructions                                 *)
(* ------------------------------------------------------------------ *)

(* NOTE: naturals, fibs, and primes are values, not functions, so they are
   evaluated as soon as this file loads. Their stubs are therefore `Empty`
   rather than `failwith "TODO"` -- a failwith here would crash the whole
   file before anything else runs. *)

(* must use iterate *)
let naturals : int stream =
  iterate (fun n -> n + 1) 0 (*Infinitely iterate n + 1 from 0, making 0,1,2...*)

(* must use iterate, with a partial application or closure over k *)
let powers_of (k : int) : int stream =
  iterate (fun n -> n*k) 1 (*Infinitely iterate n * k from 1, making 1, k, k*k (k^2), k^3...*)
(* must use zip_with in a self-referential definition; must NOT use iterate *)
let rec fibs : int stream =
  Cons (0, lazy(Cons(1, lazy(zip_with(+) fibs (tail fibs))))) (*Cons starts with the first numbers 0 and 1, use zip_with to combine streams and add neighbors from fibs and tail fibs for fibonacci's*)
(* sieve of Eratosthenes; must use filter; no hard-coded primes *)

let rec ints_onward n = Cons (n, lazy(ints_onward(n+1))) (*Count all integers starting from n*)
let rec sieve s = match s with 
  | Empty -> Empty (*If nothing to sieve, end *)
  | Cons(p,t) -> Cons (p, lazy(sieve(filter(fun n-> n mod p <> 0) (Lazy.force t))))(*Keep p as head, use filter to get rid of p's multiples, do this and sieve the rest when the new t is forced*)

let primes : int stream = sieve (ints_onward 2) (*Begin sieving at 2, the first prime as stated in the directions*)

(* ------------------------------------------------------------------ *)
(* 1.4  Test suite (ungraded; see Section 1.4 of the assignment)       *)
(* ------------------------------------------------------------------ *)

let () =
  assert (take 10 naturals = [0; 1; 2; 3; 4; 5; 6; 7; 8; 9]);
  assert (take 8 (powers_of 3) = [1; 3; 9; 27; 81; 243; 729; 2187]);
  assert (take 10 fibs = [0; 1; 1; 2; 3; 5; 8; 13; 21; 34]);
  assert (take 10 primes = [2; 3; 5; 7; 11; 13; 17; 19; 23; 29]);
  assert (take 5 (map (fun x -> x * x) naturals) = [0; 1; 4; 9; 16]);
  assert (take 5 (filter (fun x -> x mod 2 = 0) naturals) = [0; 2; 4; 6; 8]);
  assert (take 5 (zip_with ( + ) naturals (powers_of 2)) = [1; 3; 6; 11; 20]);
  Printf.printf "All tests passed. \n"
