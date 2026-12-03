open Unix

let[@inline] now () =
  (times()).tms_utime

let[@inline] time task =
  let times1 = now() in
  let result = task() in
  let times2 = now() in
  let elapsed = times2 -. times1 in
  ignore result;
  elapsed

let mean (a : float array) : float =
  let n = Array.length a in
  assert (0 < n);
  let sum = ref 0.0 in
  Array.iter (fun x -> sum := !sum +. x) a;
  !sum /. float n

let eval task =
  let repetitions = 10 in
  let times = Array.init repetitions @@ fun _i -> time task in
  mean times
