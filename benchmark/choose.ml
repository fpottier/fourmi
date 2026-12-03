(* Computing the binomial coefficients,
   with ordinary memoization,
   versus with futures. *)

(* We do not use big integers, because we do not care about overflow
   and we want to keep the computation cheap. We want to measure
   mainly the overhead of memoization, not the computation itself. *)

(* This benchmark involves [spawn] and [wait] but not [yield].
   It does not use [earliest_decisive] or its special cases. *)

module M =
  Fix.Memoize.ForHashedType(struct
    type t = int * int
    let equal : t -> t -> bool =
      fun (n1, k1) (n2, k2) -> n1 = n2 && k1 = k2
    let hash : t -> int =
      fun (n, k) -> Hashtbl.hash (Int.hash n, Int.hash k)
  end)

module Make () = struct

(* An open recursive definition. *)

let choose choose (n, k) =
  assert (0 <= k && k <= n);
  if k = 0 || k = n then 1
  else choose (pred n, pred k) + choose (pred n, k)

(* A non-memoizing definition. *)

let rec plain (n, k) =
  choose plain (n, k)

(* A memoizing definition. *)

let memo =
  M.fix choose

(* A definition that uses fourmi. *)

include Fourmi.Make()

let table = Hashtbl.create 101

let rec find key =
  try
    Hashtbl.find table key
  with Not_found ->
    let fut = spawn @@ fun () -> choose await key in
    Hashtbl.add table key fut;
    fut

and await key =
  wait (find key)

let fourmi key =
  run_fut (find key)

end (* Make *)

(* A test. *)

module Test = struct
  open Make()
  let () =
    assert (plain (4, 2) = 6);
    assert (memo (4, 2) = 6);
    assert (fourmi (4, 2) = 6)
  let () =
    let n, k = 1000, 500 in
    assert (memo (n, k) = fourmi (n, k));
    ()
end

(* A benchmark. *)

open Printf

module Benchmark = struct
  open Make()
  let () =
    [| 10; 100; 1000; 10000 |] |> Array.iter @@ fun n ->
    let k = n / 2 in
    let t = Time.eval @@ fun () -> memo (n, k) in
    printf "Computing C(%d, %d) (with memoization) requires %f seconds.\n%!"
      n k t;
    let t = Time.eval @@ fun () -> fourmi (n, k) in
    printf "Computing C(%d, %d) (with futures) requires %f seconds.\n%!"
      n k t
end

(* Output:

Computing C(10, 5) (with memoization) requires 0.000001 seconds.
Computing C(10, 5) (with futures) requires 0.000003 seconds.
Computing C(100, 50) (with memoization) requires 0.000090 seconds.
Computing C(100, 50) (with futures) requires 0.000303 seconds.
Computing C(1000, 500) (with memoization) requires 0.008601 seconds.
Computing C(1000, 500) (with futures) requires 0.017805 seconds.
Computing C(10000, 5000) (with memoization) requires 1.800517 seconds.
Computing C(10000, 5000) (with futures) requires 3.886708 seconds.

In summary, memoization using futures, spawn and wait seems between
2 and 5 times slower than memoization using native mutable state.

 *)
