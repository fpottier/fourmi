(* Skew binary random access lists -- after Okasaki. *)

type 'a rlist

(* The empty list. *)

val empty: 'a rlist
val is_empty: 'a rlist -> bool

(* Insertion and removal at the head of the list. Worst-case constant
   time. *)

val cons: 'a -> 'a rlist -> 'a rlist
val head: 'a rlist -> 'a
val tail: 'a rlist -> 'a rlist

(* Random access. Worst-case logarithmic time. *)

val lookup: int -> 'a rlist -> 'a
val update: int -> 'a -> 'a rlist -> 'a rlist

