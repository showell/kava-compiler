(* What a held container lends, for the ownership rules: what an expression
   reaches into a held variable, the type of what it reaches, the callbacks
   over its items, and the changes in place a `lent` one refuses, kava's
   `take` among them. Roc oracle: KavaOwnershipHolds
   (kava/roc/KavaOwnershipHolds.roc). *)

(* Where an expression's text starts, for the ones an argument's hold can be
   read at: a name's or a `new`'s place, through members, indexes and calls. *)
val first_place : Ast.expression -> Lexer.source_position option

(* Where an expression that reaches into a held variable starts: the held
   variable's name, optional links and chains included. *)
val reach_start : Ast.expression -> Lexer.source_position

(* How an expression reaches into a held variable: an item read (`xs[i]`),
   a field (`o.k`), or a method that gives an item back (`m.get(k)`). *)
type reach = Item | Field of string | Got of string

(* A held variable reached, and the type of what was reached. *)
type reached = { root : Ownership_paths.tracked; shape : Kava_types.shape option }

(* A callback over a held container's items: the numbers of its parameters
   that are the items, the container, and the items' type. *)
type visiting = { numbers : int list; container : Ownership_paths.container; shape : Kava_types.shape option }

(* Whether a type's values are never changed in place: a number, a string,
   a boolean or a bigint. *)
val is_value : Kava_types.shape option -> bool

(* The type of what [reach] reaches in a value of a type. *)
val reached_shape : Kava_types.shape option -> reach -> Kava_types.shape option

(* Whether a held value's items are all values. *)
val are_items_values : Kava_types.shape option -> bool

(* The held variable an expression names, or reaches into. *)
val held : Ast.expression -> Ownership_paths.flow -> reached option

(* What an expression reaches into a held variable for, when that is no
   value: the variable, and how. *)
val part : Ast.expression -> Ownership_paths.flow -> (reached * reach) option

(* The node below an expression on its left spine, as the walk goes down
   it: a binary's or a logical's left operand, a member's or an index's
   receiver, a chain's inside, a method call's receiver, another call's
   callee. None at the spine's foot. *)
val spine_child : Ast.expression -> Ast.expression option

(* What one node of a spine reaches, found from its spine child's, so each
   of a spine's nodes is found once (linear in the spine): [held] as
   [held] gives it, [part] as [part] gives it, and [place] as [first_place]
   gives it. *)
type reaching = { held : reached option; part : (reached * reach) option; place : Lexer.source_position option }

(* A node's reaching from its spine child's ([below]; None at the foot). *)
val reaching : Ast.expression -> below:reaching option -> Ownership_paths.flow -> reaching

(* Why a use that would keep what it reached in a held variable is refused. *)
val part_kept : Ownership_paths.tracked -> reach -> string

(* Whether a method gives back an item of its receiver, or a value holding
   its items (`get`, `find`, `filter`, `values`, ...). *)
val is_part_method : string -> bool

(* Whether a method changes its receiver in place, kava's `take` among them. *)
val is_changing_method : string -> bool

(* A change in place of what [receiver] names: refused when it reaches a
   `lent` parameter. *)
val change_met : receiver:Ast.expression -> change:string -> at:Lexer.source_position -> Ownership_paths.flow -> unit

(* A call of a method that changes its receiver, held to [change_met]; the
   receiver's reaching found by the walk's spine. *)
val method_change_met : Ast.expression -> receiver:reaching -> Ownership_paths.flow -> unit

(* A call of `take`: placed for the modes to write. *)
val take_met : callee:Ast.expression -> call_at:Lexer.source_position -> Ownership_paths.flow -> unit

(* Whether a call visits a held container's items with its first argument,
   a callback; [receiver] is the method's receiver's reaching, [count] the
   call's arguments. *)
val visiting : callee:Ast.expression -> receiver:reaching -> count:int -> visiting option
