(* The one home of the rule that holds back an owner's old value while a
   loop walks it: Lower tells each event to [event] and carries out what it
   says (walk_holds.ml's header has the rule). *)

(* What Lower lends: its code, and the pieces only it knows. *)
type lowering = {
  code : Code.t;
  flag_local : unit -> int;  (* a new i32 local *)
  owner_value : Binding.t -> int;  (* a new local holding the owner's value, read where the code stands *)
  release : Binding.t -> (unit -> unit) option;  (* the owner's boxed value on the stack released, when Lower releases this owner *)
}

type event =
  | Loop_met of Ast.expression  (* a for-of's iterable, before the loop's blocks *)
  | Loop_entered of { iterable_value : int; depth : int }  (* after the loop's entry in Lower's loops: the iterable's local; the loop's depth, its own entry counted *)
  | Loop_left  (* the loop's falling exit, a break to it *)
  | Owner_given of { owner : Binding.t; old : int; release : unit -> unit; is_given_back : bool }  (* an owner given a new value, its old one in [old]; [release] releases the old value on the stack *)
  | Jumped of { depth : int }  (* a break or a continue to the loop at [depth]; a return is depth 0 *)
  | Copy_entered  (* an inlined copy: the walks around hidden from it *)
  | Copy_left

(* One function's walks. *)
type t

val create : unit -> t

(* The one entry: the event's code emitted into [lowering.code]. *)
val event : t -> lowering -> event -> unit
