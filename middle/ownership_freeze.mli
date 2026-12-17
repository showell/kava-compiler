(* What changes a root while something of it is lent, the freeze A4 and B
   share (docs/ITEM_LOANS.md, "A4" and B's check 4), its one home: a store
   through the root at any depth, a changing method called on it or a part
   of it, and the root passed `inout` or `own`. Giving the root's name a
   new value changes nothing it held, so it is no change here. *)

(* A step down a path: a field, or an item by any key. *)
type step = Field of string | Item

(* A path's root and its steps from it, through members, items, and a
   Map's `entries()`, `values()` or `keys()`. *)
val path : Ast.expression -> (Binding.t * step list) option

(* A change of the root: where it is written, the byte past the node that
   makes it (it happens once its parts are read), and how it is said. *)
type change = { at : Lexer.source_position; done_at : int; what : string }

(* Every change in [statements], functions written there included, in
   written order, of the path [frozen] names (its root and steps): a change
   at a path that starts it or that it starts, so a store into a sibling
   field is none; [argument_hold] says how the argument starting at a place
   is written. *)
val changes : frozen:Binding.t * step list -> argument_hold:(Lexer.source_position -> Kava_types.hold) -> Ast.statement list -> change list

(* A change and the item it is made under: the item's name and its use
   after the change. *)
type live_change = { change : change; item : string; used_at : Lexer.source_position }

(* A4: the first of [changes] made while one of [items] (a loop's item
   variables) is live in [body], the loop's body: the item used after the
   change's node, or used in a loop inside the body that also holds the
   change, since that loop comes round again. *)
val live_change : items:Binding.t list -> changes:change list -> Ast.statement -> live_change option
