(* A type of complete binary trees. The number of elements in
   such a tree is a power of two, minus one. *)

type 'a tree =
  | Leaf of 'a
  | Node of 'a * 'a tree * 'a tree

(* A skew binary random access list. This corresponds to a
   number system in which the weights of digits are 1, 3, 7,
   15, ... Each digit is 0, 1, or 2, but only the lowest
   non-zero digit can be 2. The representation of numbers
   is sparse (zero digits are not represented). A 1 digit
   is represented as a pair of its weight and a tree whose
   number of elements is equal to that weight. A 2 digit
   is represented as a sequence of two trees of identical
   weight. *)

type 'a rlist =
  | Nil
  | Cons of int * 'a tree * 'a rlist

let empty =
  Nil

let[@inline] is_empty = function
  | Nil ->
      true
  | Cons _ ->
      false

(* Insertion of a new element is analogous to incrementing a number. *)

let cons (x : 'a) (ts : 'a rlist) =
  match ts with
  | Cons (w1, t1, Cons (w2, t2, rest)) when w1 = w2 ->
      (* The lowest non-zero digit is a 2. *)
      (* Reset that digit to 0, and increment the next digit from 0 to 1 or from 1 to 2. *)
      (* (Yes, this requires some thought.) *)
      Cons (1 + w1 + w2, Node (x, t1, t2), rest)
  | _ ->
      (* The lowest non-zero digit is a 1. *)
      (* Introduce a new weight of 1. *)
      (* This increments the smallest digit from 0 to 1 or from 1 to 2. *)
      (* (Yup, again requires some thought.) *)
      Cons (1, Leaf x, ts)

(* The first element is easy to obtain: it is the root element of the
   first tree. *)

let head = function
  | Nil ->
      raise Not_found
  | Cons (_, (Leaf x | Node (x, _, _)), _) ->
      x

(* [tail] returns the children of the root (if any) back to the front
   of the list, where they become a new 2 digit. *)

let tail = function
  | Nil ->
      raise Not_found
  | Cons (_, Leaf _, ts) ->
      ts
  | Cons (w, Node (_, t1, t2), ts) ->
      let w = w / 2 in
      Cons (w, t1, Cons (w, t2, ts))

(* To look up an element by its index, we first search the list for
   the right tree, then search the tree for the right element. When a
   searching a tree, we keep track of the size of the current tree. *)

let out_of_bounds : exn =
  Invalid_argument "SkewBinaryRandomAccessList: index out of bounds"

let rec lookup_tree w i t =
  assert (i < w);
  match t with
  | Leaf x ->
      assert (w = 1 && i = 0);
      x
  | Node (x, t1, t2) ->
      if i = 0 then
	x
      else
	let w = w / 2 in
	if i <= w then
	  lookup_tree w (i-1) t1      (* go left *)
	else
	  lookup_tree w (i-1-w) t2    (* go right *)

let rec lookup i = function
  | Nil ->
      raise out_of_bounds
  | Cons (w, t, ts) ->
      if i < w then lookup_tree w i t (* this is the right tree *)
      else lookup (i - w) ts          (* look further *)

let rec update_tree w i y t =
  assert (i < w);
  match t with
  | Leaf _x ->
      assert (w = 1 && i = 0);
      Leaf y
  | Node (x, t1, t2) ->
      if i = 0 then
	Node (y, t1, t2)
      else
	let w = w / 2 in
	if i <= w then
	  Node (x, update_tree w (i-1) y t1, t2)
	else
	  Node (x, t1, update_tree w (i-1-w) y t2)

let rec update i y = function
  | Nil ->
      raise out_of_bounds
  | Cons (w, t, ts) ->
      if i < w then Cons (w, update_tree w i y t, ts) (* this is the right tree *)
      else Cons (w, t, update (i - w) y ts)           (* look further *)
