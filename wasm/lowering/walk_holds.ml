(* The one home of the rule that holds back an owner's old value while a
   loop walks it (ITEM_LOANS A4: a walked value's free waits for the loop).
   Lower tells it each event, through its one entry ([event]), and carries
   out what it says; no other place decides or records a walk's hold.

   A walk is a for-of whose iterable may reach an owner Lower releases
   (Ownership_freeze.roots: the owner's own name, a part of it, either arm
   of a conditional; one walk for each such owner). Each walk keeps:
   - the local holding the owner's value the walk lies in: the iterable's
     own local when the loop walks the owner's name, else the owner's value
     read as the loop is met (the part walked lies in it);
   - its depth in Lower's loops (its own loop counted), for the jumps;
   - its i32 flag, cleared as the loop is met, set to 1 only when a new
     value given to the owner inside the loop left the walked value
     unreleased (the code review's finding 1): only then is the walked
     value this walk's to release. A value the loop walks that was handed
     over, released by its scope, or returned is no longer the walk's.

   The events and what each emits:
   - Loop_met (before the loop's blocks): each walk's flag cleared, the
     owner's value read when the iterable is not its name;
   - Loop_entered (after the loop's entry in Lower's loops): its walks open;
   - Owner_given (an owner given a new value, its old one in a local): each
     open walk of that old value takes its release (its flag set); the old
     value is released now only when no open walk of the owner holds it;
   - Loop_left (the loop's falling exit, a break to it): its walks closed,
     then each one's held release;
   - Jumped (a break or a continue to a loop, a return at depth 0): the held
     releases of the walks deeper than the loop jumped to;
   - Copy_entered and Copy_left (an inlined copy): the walks around are
     hidden from the copy, whose jumps and returns leave none of them (the
     focused review's finding).

   A held release runs when the walk's flag is set and no open walk around
   it, of the same owner, lies in the same value: that outer walk had its
   flag set by the same Owner_given, so it releases the value at its own
   exit instead.

   A for-of over a string's characters holds no owner here: a string has
   no owner to release, and its guard is String_counts' (action_at's Hold:
   the walked string takes a unit for the loop's scope, so neither an
   append to its name nor a drop touches the block under the walk). *)

open Ast

(* What Lower lends: its code, and the pieces only it knows. *)
type lowering = {
  code : Code.t;
  flag_local : unit -> int;  (* a new i32 local *)
  owner_value : Binding.t -> int;  (* a new local holding the owner's value, read where the code stands *)
  release : Binding.t -> (unit -> unit) option;  (* the owner's boxed value on the stack released, when Lower releases this owner *)
}

type event =
  | Loop_met of expression  (* the for-of's iterable *)
  | Loop_entered of { iterable_value : int; depth : int }  (* the iterable's local; the loop's depth in Lower's loops, its own entry counted *)
  | Loop_left
  | Owner_given of { owner : Binding.t; old : int; release : unit -> unit; is_given_back : bool }  (* [release] releases the old value on the stack *)
  | Jumped of { depth : int }  (* the depth of the loop jumped to; 0 for a return *)
  | Copy_entered
  | Copy_left

type start = { owner : Binding.t; flag : int; owner_value : int option }
type walk = { walked : Binding.t; value : int; depth : int; flag : int }

type t = {
  mutable walks : walk list;  (* the open walks around the code, innermost first *)
  mutable met : start list list;  (* the loops met and not yet entered, innermost first *)
  mutable entered : walk list list;  (* each open loop's walks, innermost first *)
  mutable hidden : walk list list;  (* the walks each open inlined copy hides *)
}

let create () = { walks = []; met = []; entered = []; hidden = [] }

let add (l : lowering) instruction = Code.add l.code instruction
let local_get l n = add l (Wasm_instr.Local_get (Local_index.of_int n))
let local_set l n = add l (Wasm_instr.Local_set (Local_index.of_int n))
let i32_const l n = add l (Wasm_instr.I32_const (Wasm_i32.of_int32 (Int32.of_int n)))
let numeric l op = add l (Wasm_instr.Numeric op)

(* Under the condition on the stack, [body]. *)
let under (l : lowering) body =
  let label = Code.if_ l.code Block_type.Empty in
  body ();
  Code.end_ l.code label

let is_owner_walked binding (w : walk) : bool = Binding.compare w.walked binding = 0

let met t l (iterable : expression) =
  let starts =
    List.filter_map
      (fun binding ->
        if l.release binding = None then None
        else begin
          let flag = l.flag_local () in
          i32_const l 0;
          local_set l flag;
          let owner_value =
            match iterable with
            | Name (_, Local { binding = named; _ }, _) when Binding.compare named binding = 0 -> None
            | _ -> Some (l.owner_value binding)
          in
          Some { owner = binding; flag; owner_value }
        end)
      (Ownership_freeze.roots iterable)
  in
  t.met <- starts :: t.met

let entered t ~iterable_value ~depth =
  match t.met with
  | [] -> invalid_arg "Walk_holds: a loop entered that was never met"
  | starts :: rest ->
      t.met <- rest;
      let opened =
        Long_lists.map
          (fun { owner; flag; owner_value } ->
            let w = { walked = owner; value = Option.value owner_value ~default:iterable_value; depth; flag } in
            t.walks <- w :: t.walks;
            w)
          starts
      in
      t.entered <- opened :: t.entered

(* A walk's held release: its flag set, and no open walk of the same owner
   around it lying in the same value. *)
let held_released t l (w : walk) =
  match l.release w.walked with
  | Some release ->
      let outer = List.filter (fun (o : walk) -> o != w && is_owner_walked w.walked o && o.depth < w.depth) t.walks in
      local_get l w.flag;
      List.iter (fun (o : walk) -> local_get l w.value; local_get l o.value; numeric l Numeric_op.I64_ne; numeric l Numeric_op.I32_and) outer;
      under l (fun () ->
          local_get l w.value;
          release ())
  | None -> ()

let left t l =
  match t.entered with
  | [] -> invalid_arg "Walk_holds: a loop left that was never entered"
  | walks :: rest ->
      t.entered <- rest;
      List.iter
        (fun (w : walk) ->
          t.walks <- List.filter (fun (o : walk) -> o != w) t.walks;
          held_released t l w)
        walks

let given t l ~owner ~old ~release ~is_given_back =
  let walks = List.filter (is_owner_walked owner) t.walks in
  (* A walk's held release is its owner's deep plan (held_released), right
     for every new value but a give-back's (`xs = xs.filter(...)`), whose
     old value keeps only its record and items block. The ownership rules
     refuse a give-back inside a walk of its owner, so none reaches here; one
     that does stops, never released by the wrong plan (q239). *)
  if is_given_back && walks <> [] then invalid_arg "Walk_holds: a give-back inside a walk of its owner, whose held release would take the deep plan (q239)";
  (* Each walk of the old value takes its release (its flag set). *)
  List.iter
    (fun (w : walk) ->
      local_get l old; local_get l w.value; numeric l Numeric_op.I64_eq;
      under l (fun () -> i32_const l 1; local_set l w.flag))
    walks;
  i32_const l 1;
  List.iter (fun (w : walk) -> local_get l old; local_get l w.value; numeric l Numeric_op.I64_ne; numeric l Numeric_op.I32_and) walks;
  under l (fun () ->
      local_get l old;
      release ())

(* The one entry. *)
let event t l = function
  | Loop_met iterable -> met t l iterable
  | Loop_entered { iterable_value; depth } -> entered t ~iterable_value ~depth
  | Loop_left -> left t l
  | Owner_given { owner; old; release; is_given_back } -> given t l ~owner ~old ~release ~is_given_back
  | Jumped { depth } -> List.iter (fun (w : walk) -> if w.depth > depth then held_released t l w) t.walks
  | Copy_entered ->
      t.hidden <- t.walks :: t.hidden;
      t.walks <- []
  | Copy_left -> (
      match t.hidden with
      | [] -> invalid_arg "Walk_holds: an inlined copy left that was never entered"
      | walks :: rest ->
          t.hidden <- rest;
          t.walks <- walks)
