(* What changes a root while something of it is lent, the freeze A4 and B
   share (docs/ITEM_LOANS.md, "A4" and B's check 4), its one home: a store
   through the root at any depth, a changing method called on it or a part
   of it (a builtin's, or one of the program's that stores into `this`),
   and the root passed `inout`, `own`, or bare to a parameter with no type
   and no ownership word. Giving the root's name a new value changes
   nothing it held, so it is no change here. *)

(* A step down a path: a field, or an item by any key. *)
type step = Field of string | Item

(* A path's root and its steps from it, through members, items, a Map's
   `entries()`, `values()` or `keys()`, and a method that gives an item
   (`get`, `find`, ...: Ownership_holds.is_part_method) as an item. *)
val path : Ast.expression -> (Binding.t * step list) option

(* A change of the root: where it is written, the byte past the node that
   makes it (it happens once its parts are read), and how it is said. *)
type change = { at : Lexer.source_position; done_at : int; what : string }

(* A method call's receiver, its method's name and where the name is
   written: `r.m`, `r?.m`, `r["m"]`, `r?.["m"]`. *)
val called_method : Ast.expression -> (Ast.expression * string * Lexer.source_position) option

(* What a change is judged by beyond the tree: how each argument is written,
   whether a program's method of a name changes what it is called on, and
   whether a call's argument numbered [number] goes to a parameter that may
   change what it is given (one with no type and no ownership word). *)
type judged = {
  argument_hold : Lexer.source_position -> Kava_types.hold;
  item_roots : Binding.t -> Binding.t list;  (* the containers a variable is a loop's or a callback's item of; none for A4 *)
  program_method_changes : string -> bool;
  may_change_bare : callee:Ast.expression -> number:int -> bool;
}

(* What the flow knows to judge a change by. *)
val flow_judged : Ownership_paths.flow -> judged

(* [judged], counting a change through an item of the root (a loop's or a
   callback's, Ownership_handlings.item_chain, A2's root counting) as a
   change of the root: B's freeze. A4 doesn't, since a loop changes its own
   item in place. *)
val through_items : judged -> Ownership_paths.flow -> judged

(* Every change in [statements], functions written there included, in
   written order, of the path [frozen] names (its root and steps): a change
   at a path that starts it or that it starts, so a store into a sibling
   field is none; [argument_hold] says how the argument starting at a place
   is written. *)
val changes : frozen:Binding.t * step list -> judged:judged -> Ast.statement list -> change list

(* Where [statements] hand the owned [root] over or lend it for change by
   its bare name (an `own` or `inout` argument, a new name's value, an
   array or record literal's part), and how, for the refusal of a loop
   walking [root] (the owned-frees lane's finding 3). *)
val root_handed : root:Binding.t -> argument_hold:(Lexer.source_position -> Kava_types.hold) -> Ast.statement list -> (Lexer.source_position * string) option

(* Where [statements] drop the part a loop walks ([walked], its root and
   steps) or what holds it, and how: a store at a path that starts it, or a
   Map's `set` or `delete` of a value that starts it (the owned-frees
   lane's finding 2: a dropped part is freed at the drop). *)
val walked_dropped : walked:Binding.t * step list -> Ast.statement list -> (Lexer.source_position * string) option

(* A change and the item it is made under: the item's name and its use
   after the change. *)
type live_change = { change : change; item : string; used_at : Lexer.source_position }

(* A4: the first of [changes] made while one of [items] (a loop's item
   variables) is live in [body], the loop's body: the item used after the
   change's node, or used in a loop inside the body that also holds the
   change, since that loop comes round again. *)
val live_change : items:Binding.t list -> changes:change list -> Ast.statement -> live_change option
