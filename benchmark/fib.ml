(* Computing the Fibonacci sequence. *)

(* This benchmark does not involve memoization. *)

(* We do not use bignums because we are not worried about overflow
   and we do not wish to compute exponentially large numbers. Our
   main purpose is to measure the overhead of [yield]. *)

(* A direct iterative definition. *)

let rec fib f0 f1 n =
  if n = 0 then f0
  else if n = 1 then f1
  else
    let f2 = f0 + f1 in
    fib f1 f2 (n-1)

let fib n =
  fib 0 1 n

let fib2 n =
  fib n + fib n

(* A definition that uses fourmi and involves [yield]
   once every [period] iterations. *)

let period =
  1000

module Make () = struct
  open Fourmi.Make()

  let rec fourmi f0 f1 n =
    if n = 0 then f0
    else if n = 1 then f1
    else
      let f2 = f0 + f1 in
      if n mod period = 0 then yield();
      fourmi f1 f2 (n-1)

  let fourmi n =
    fourmi 0 1 n

  let run_fourmi n =
    run @@ fun () ->
    fourmi n

  let run_fourmi2 n =
    let fut1 = spawn @@ fun () -> fourmi n
    and fut2 = spawn @@ fun () -> fourmi n in
    run @@ fun () ->
    wait fut1 + wait fut2

end

(* A test. *)

module Test = struct
  open Make()
  let () =
    assert (fib 10 = 55);
    assert (run_fourmi 10 = 55);
    assert (fib 1000 = run_fourmi 1000)
end

(* A benchmark. *)

open Printf

module Benchmark = struct
  open Make()
  let () =
    [| 1000; 10000; 100000; 1000000; 10000000 |] |> Array.iter @@ fun n ->
    let t1 = Time.eval @@ fun () -> fib2 n in
    printf "Computing fib(%d) (twice in sequence, without yielding) requires %f seconds.\n%!" n t1;
    let t2 = Time.eval @@ fun () -> run_fourmi2 n in
    printf "Computing fib(%d) (twice in parallel, while yielding every %d turns) requires %f seconds.\n%!" n period t2;
    printf "The ratio is %f.\n%!" (t2 /. t1)
end

(* Results:

With period 1:

Computing fib(1000) (twice in sequence, without yielding) requires 0.000003 seconds.
Computing fib(1000) (twice in parallel, while yielding every 1 turns) requires 0.000083 seconds.
The ratio is 27.633333.
Computing fib(10000) (twice in sequence, without yielding) requires 0.000049 seconds.
Computing fib(10000) (twice in parallel, while yielding every 1 turns) requires 0.001423 seconds.
The ratio is 28.753535.
Computing fib(100000) (twice in sequence, without yielding) requires 0.000329 seconds.
Computing fib(100000) (twice in parallel, while yielding every 1 turns) requires 0.007702 seconds.
The ratio is 23.383121.
Computing fib(1000000) (twice in sequence, without yielding) requires 0.001768 seconds.
Computing fib(1000000) (twice in parallel, while yielding every 1 turns) requires 0.059610 seconds.
The ratio is 33.706814.
Computing fib(10000000) (twice in sequence, without yielding) requires 0.017136 seconds.
Computing fib(10000000) (twice in parallel, while yielding every 1 turns) requires 0.594999 seconds.
The ratio is 34.721365.

With period 10:

Computing fib(1000) (twice in sequence, without yielding) requires 0.000003 seconds.
Computing fib(1000) (twice in parallel, while yielding every 10 turns) requires 0.000016 seconds.
The ratio is 5.233333.
Computing fib(10000) (twice in sequence, without yielding) requires 0.000025 seconds.
Computing fib(10000) (twice in parallel, while yielding every 10 turns) requires 0.000250 seconds.
The ratio is 10.008000.
Computing fib(100000) (twice in sequence, without yielding) requires 0.000425 seconds.
Computing fib(100000) (twice in parallel, while yielding every 10 turns) requires 0.001906 seconds.
The ratio is 4.487053.
Computing fib(1000000) (twice in sequence, without yielding) requires 0.002518 seconds.
Computing fib(1000000) (twice in parallel, while yielding every 10 turns) requires 0.010495 seconds.
The ratio is 4.167692.
Computing fib(10000000) (twice in sequence, without yielding) requires 0.017229 seconds.
Computing fib(10000000) (twice in parallel, while yielding every 10 turns) requires 0.098643 seconds.
The ratio is 5.725549.

With period 100:

Computing fib(1000) (twice in sequence, without yielding) requires 0.000003 seconds.
Computing fib(1000) (twice in parallel, while yielding every 100 turns) requires 0.000009 seconds.
The ratio is 3.133333.
Computing fib(10000) (twice in sequence, without yielding) requires 0.000025 seconds.
Computing fib(10000) (twice in parallel, while yielding every 100 turns) requires 0.000101 seconds.
The ratio is 4.040000.
Computing fib(100000) (twice in sequence, without yielding) requires 0.000452 seconds.
Computing fib(100000) (twice in parallel, while yielding every 100 turns) requires 0.000895 seconds.
The ratio is 1.978333.
Computing fib(1000000) (twice in sequence, without yielding) requires 0.002804 seconds.
Computing fib(1000000) (twice in parallel, while yielding every 100 turns) requires 0.004746 seconds.
The ratio is 1.692859.
Computing fib(10000000) (twice in sequence, without yielding) requires 0.017314 seconds.
Computing fib(10000000) (twice in parallel, while yielding every 100 turns) requires 0.039657 seconds.
The ratio is 2.290394.

With period 1000:

Computing fib(1000) (twice in sequence, without yielding) requires 0.000003 seconds.
Computing fib(1000) (twice in parallel, while yielding every 1000 turns) requires 0.000008 seconds.
The ratio is 2.666667.
Computing fib(10000) (twice in sequence, without yielding) requires 0.000025 seconds.
Computing fib(10000) (twice in parallel, while yielding every 1000 turns) requires 0.000062 seconds.
The ratio is 2.476000.
Computing fib(100000) (twice in sequence, without yielding) requires 0.000289 seconds.
Computing fib(100000) (twice in parallel, while yielding every 1000 turns) requires 0.000702 seconds.
The ratio is 2.432086.
Computing fib(1000000) (twice in sequence, without yielding) requires 0.002883 seconds.
Computing fib(1000000) (twice in parallel, while yielding every 1000 turns) requires 0.003697 seconds.
The ratio is 1.282459.
Computing fib(10000000) (twice in sequence, without yielding) requires 0.017392 seconds.
Computing fib(10000000) (twice in parallel, while yielding every 1000 turns) requires 0.029661 seconds.
The ratio is 1.705451.

So, it certainly appears that the cost of [yield] can be very high.
This is particularly apparent in this benchmark where almost no
computation takes place between two opportunities to call [yield].

 *)
