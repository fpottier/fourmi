open Printf
open Generate
module L = SkewBinaryRandomAccessList

(* Environments. *)

type 'a env =
  'a L.rlist

let empty =
  L.empty

let lookup env x =
  L.lookup x env

let extend env v =
  L.cons v env

let rec number i env =
  if L.is_empty env then
    []
  else
    let ty = L.head env
    and env = L.tail env in
    (i, ty) :: number (i+1) env

(* Splitting a random budget. *)

let split budget =
  if budget = 0 then
    0, 0
  else
    let budget1 = Random.int (budget+1) in
    budget1, budget - budget1

(* The (untyped) syntax of a task. *)

type syntax =
| Var :
    int -> syntax
| BoolLit :
    bool -> syntax
| Let :
    syntax * syntax -> syntax
| Yield :
    syntax
| Conjunction :
    syntax * syntax -> syntax
| Disjunction :
    syntax * syntax -> syntax
| Spawn :
    syntax -> syntax
| Wait :
    syntax -> syntax

(* de Bruijn indices. *)

let rec occurs (x : int) (s : syntax) =
  match s with
  | Var y ->
      x = y
  | BoolLit _
  | Yield
    -> false
  | Conjunction (s1, s2)
  | Disjunction (s1, s2)
    -> occurs x s1 || occurs x s2
  | Let (s1, s2) ->
      occurs x s1 || occurs (x+1) s2
  | Spawn s
  | Wait s ->
      occurs x s

let rec lift limit k s =
  match s with
  | Var x ->
      if x < limit then s else Var (x + k)
  | BoolLit _
  | Yield
    -> s
  | Conjunction (s1, s2) ->
      Conjunction (lift limit k s1, lift limit k s2)
  | Disjunction (s1, s2) ->
      Disjunction (lift limit k s1, lift limit k s2)
  | Let (s1, s2) ->
      Let (lift limit k s1, lift (limit+1) k s2)
  | Spawn s ->
      Spawn (lift limit k s)
  | Wait s ->
      Wait (lift limit k s)

let[@inline] up k s =
  lift 0 k s

let yield s =
  Let (Yield, up 1 s)

(* A printer. *)

(* Variables are converted on the fly to de Bruijn levels. *)

module P = struct
open PPrint

let nested w doc =
  (* Indent by 2, then emit a breakable space of width [w], followed with [doc]. *)
  nest 2 (break w ^^ doc)

let parens doc =
  lparen ^^ nested 0 doc ^^ break 0 ^^ rparen

let rec syntax0 n (s : syntax) : document =
  group @@
  match s with
  | Var x ->
      let x = n-1 - x in
      utf8format "x%d" x
  | BoolLit b ->
      utf8format "%b" b
  | _ ->
      parens (syntax n s)

and syntax1 n (s : syntax) : document =
  group @@
  match s with
  | Var _
  | BoolLit _ ->
      syntax0 n s
  | Let (s1, s2) ->
      (* Costly; but helpful? If the variable is not used, replace it
         with a wildcard pattern. *)
      let x =
        if occurs 0 s2 then sprintf "x%d" n
        else "_"
      in
      group (
        utf8format "let %s =" x ^^
        nested 1 (syntax1 n s1) ^/^
        utf8format "in"
      ) ^^ hardline ^^
      syntax1 (n+1) s2
  | Yield ->
      utf8format "yield()"
  | Conjunction (s1, s2) ->
      utf8format "conjunction" ^/^
      task n s1 ^/^
      task n s2
  | Disjunction (s1, s2) ->
      utf8format "disjunction" ^/^
      task n s1 ^/^
      task n s2
  | Spawn s ->
      utf8format "spawn" ^/^
      task n s
  | Wait s ->
      utf8format "wait" ^/^
      syntax0 n s

and syntax n (s : syntax) : document =
  syntax1 n s

and task n (s : syntax) : document =
  lparen ^^
  utf8format "fun () ->" ^^
  nested 1 (syntax n s) ^^
  break 0 ^^
  rparen

let print (c : out_channel) (s : syntax) : unit =
  PPrint.ToChannel.pretty 0.8 80 c (syntax 0 s ^^ hardline)

end (* P *)

(* Types. *)

type ty =
  | TyBool
  | TyFut of ty

let types =
  [| TyBool; TyFut TyBool; TyFut (TyFut TyBool) |]

let weights =
  [| 4; 4; 2 |]

let generate_type () =
  types.(draw weights)

(* A generator of random well-typed tasks. *)

(* [env] maps variables to types. *)

(* [budget] is the desired size. *)

(* [target] is the desired type. *)

(* If [top] is true then generating a [let] construct is permitted,
   otherwise it is disallowed. This is used to avoid nesting [let]
   construct in an unnatural (and unnecessary) way. *)

let var (env : ty env) (target : ty) : syntax choices =
  number 0 env
  |> List.filter_map (fun (i, ty) -> if ty = target then Some (Var i) else None)
  |> Array.of_list
  |> constants 1

let rec closed (target : ty) : syntax =
  match target with
  | TyBool ->
      BoolLit (Random.bool())
  | TyFut target ->
      Spawn (closed target)

let closed (target : ty) : syntax choices =
  singleton 1 @@ fun () ->
  closed target

let rec conjunction (env : ty env) (target : ty) (budget : int) : syntax choices =
  match target with
  | TyBool ->
      singleton 1 @@ fun () ->
      let budget1, budget2 = split budget in
      Conjunction (
        generate true env TyBool budget1,
        generate true env TyBool budget2
      )
  | _ ->
      nope

and disjunction (env : ty env) (target : ty) (budget : int) : syntax choices =
  match target with
  | TyBool ->
      singleton 1 @@ fun () ->
      let budget1, budget2 = split budget in
      Disjunction (
        generate true env TyBool budget1,
        generate true env TyBool budget2
      )
  | _ ->
      nope

and spawn (env : ty env) (target : ty) (budget : int) : syntax choices =
  match target with
  | TyFut target ->
      singleton 1 @@ fun () ->
      Spawn (generate true env target budget)
  | _ ->
      nope

and wait (env : ty env) (target : ty) (budget : int) : syntax choices =
  singleton 1 @@ fun () ->
  Wait (generate false env (TyFut target) budget)

and local (env : ty env) (target : ty) (budget : int) : syntax choices =
  singleton 3 @@ fun () ->
  let ty = generate_type() in
  let budget1, budget2 = split budget in
  Let (
    generate false env ty budget1,
    let env = extend env ty in
    generate true env target budget2
  )

and generate (top : bool) (env : ty env) (target : ty) (budget : int) : syntax =
  assert (0 <= budget);
  if budget = 0 then
    (* The target size is zero. Produce a variable or a closed expression
       of the desired type. *)
    choose (
      var env target @
      closed target
    )
  else
    (* The target size is nonzero. *)
    yield @@
    (* Produce a conjunction or disjunction. *)
    let budget = budget - 1 in
    choose (
      conjunction env target budget @
      disjunction env target budget @
      spawn env target budget @
      wait env target budget @
      if top then local env target budget else [||]
    )

(* A normalizer. *)
(* TODO
let rec normalize (s : syntax) : syntax =
  match s with
  | Var _
  | BoolLit _
  | Yield
    -> s
  | Conjunction (s1, s2) ->
      Conjunction (normalize s1, normalize s2)
  | Disjunction (s1, s2) ->
      Disjunction (normalize s1, normalize s2)
  | Spawn s ->
      Spawn (normalize s)
  | Wait s ->
      Wait (normalize s)

and seq s1 s2 =
  match s1 with
  | Let (s1a, s1b) ->
*)

(* A type-preserving shrinker. *)

let rec shrink budget (s : syntax) : syntax =
  assert (0 <= budget);
  if budget = 0 then s
  else
    let budget = budget - 1 in
    match s with
    | Var _
    | BoolLit _
    | Yield
      ->s
    | Let (s1, s2) ->
        if Random.bool() && not (occurs 0 s2) then
          let budget1, budget2 = split budget in
          Let (shrink budget1 s1, shrink budget2 s2)
        else
          (* Drop all of [s1]. *)
          shrink budget s2
    | Conjunction (s1, s2) ->
        if Random.bool() then
          (* Drop the conjunction. *)
          if Random.bool() then shrink budget s1 else shrink budget s2
        else
          let budget1, budget2 = split budget in
          Conjunction (shrink budget1 s1, shrink budget2 s2)
    | Disjunction (s1, s2) ->
        if Random.bool() then
          (* Drop the conjunction. *)
          if Random.bool() then shrink budget s1 else shrink budget s2
        else
          let budget1, budget2 = split budget in
          Disjunction (shrink budget1 s1, shrink budget2 s2)
    | Spawn s ->
        Spawn (shrink budget s)
    | Wait s ->
        Wait (shrink budget s)

(* The signature of an implementation. *)

module type S = sig
  type 'a task = unit -> 'a
  val run : 'a task -> 'a
  val yield : unit -> unit
  val conjunction : bool task -> bool task -> bool
  val disjunction : bool task -> bool task -> bool
  type 'a future
  val spawn: 'a task -> 'a future
  val wait : 'a future -> 'a
end

(* An interpreter of (well-typed) tasks. *)

module Eval (I : S) = struct

(* Values. *)

type value =
  | VBool of bool
  | VUnit
  | VFut of value I.future

let vBool b =
  VBool b

let asBool v =
  match v with VBool b -> b | _ -> assert false

let vUnit () =
  VUnit

let _asUnit v =
  match v with VUnit -> () | _ -> assert false

let vFut fut =
  VFut fut

let asFut v =
  match v with VFut fut -> fut | _ -> assert false

let rec eval env (s : syntax) : value =
  match s with
  | Var x ->
      lookup env x
  | BoolLit b ->
      b
      |> vBool
  | Let (s1, s2) ->
      let v1 = eval env s1 in
      let env = extend env v1 in
      eval env s2
  | Yield ->
      I.yield()
      |> vUnit
  | Conjunction (s1, s2) ->
      I.conjunction
        (fun () -> eval env s1 |> asBool)
        (fun () -> eval env s2 |> asBool)
      |> vBool
  | Disjunction (s1, s2) ->
      I.disjunction
        (fun () -> eval env s1 |> asBool)
        (fun () -> eval env s2 |> asBool)
      |> vBool
  | Spawn s ->
      I.spawn (fun () -> eval env s)
      |> vFut
  | Wait s ->
      I.wait (eval env s |> asFut)

let run (s : syntax) : value =
  I.run (fun () -> eval empty s)

end

(* The reference implementation. *)
module R = Eval(Reference)

(* The candidate implementation. *)
module F = Fourmi.Make()
module C = Eval(F)

(* Comparing a reference value and a candidate value. *)

let related (v1 : R.value) (v2 : C.value) =
  match v1, v2 with
  | VBool b1, VBool b2 ->
      b1 = b2
  | VUnit, VUnit ->
      true
  | VFut _, VFut _ ->
      (* The type ['a future] is opaque. *)
      assert false
  | _, _ ->
      assert false

(* One test run. *)

exception Failed

let run s =
  let rv = R.run s in
  let cv = C.run s in
  if not (related rv cv) then
    raise Failed

(* One test run, with shrinking iterations [sh]. *)

exception FailedAndShrunk of syntax

let rec test sh s =
  try
    run s
  with Failed ->
    if sh = 0 then
      raise (FailedAndShrunk s)
    else
      let s' = shrink 1 s in
      let budget = sh - 1 in
      test budget s';
      (* The failure has disappeared. Not good. Keep [s] and continue. *)
      test budget s

let test budget =
  let s = generate true empty TyBool budget in
  try
    test 10 s
  with FailedAndShrunk s ->
    P.print stderr s;
    exit 1

(* TODO temporary *)

let () =
  if true then begin
    let s = generate true empty TyBool 15 in
    P.print stderr s;
    exit 0
  end

(* The main program. *)

let iterations =
  20000

let budget =
  3000

let debug =
  true

let () =
  for i = 1 to iterations do
    if debug then eprintf "[test]      Starting test #%d...\n%!" i;
    test budget
  done;
  eprintf "Successfully performed %d test runs.\n%!" iterations
