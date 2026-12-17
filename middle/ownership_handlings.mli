(* How the code around a value handles it, for the ownership rules: the
   methods and operands that keep or lend it, and a call's argument by its
   hold and its callee's parameter. Roc oracle: KavaOwnershipHandlings
   (kava/roc/KavaOwnershipHandlings.roc). *)

(* Whether a method may give back its receiver itself (a string's `slice` of
   the whole): called on an owned value, it would share it. *)
val is_self_giving_method : string -> bool

(* Whether an operand of `+` makes the sum a new value whatever the other
   is: a string of at least one character, or a number. *)
val is_lengthening : Ast.expression -> bool

val is_console_log : Ast.expression -> bool

(* Whether an expression names the variable anywhere outside a function
   written in it. *)
val names_variable : Ast.expression -> Binding.t -> bool

(* The parameter of a declared callee: the callee's name, the parameter's,
   and its hold. *)
type parameter = { callee : string; name : string; hold : Kava_types.hold; is_unchanging : bool }

(* The callee's parameter numbered [number], when the program declares the
   callee. *)
val parameter : callee:Ast.expression -> number:int -> Ownership_paths.flow -> parameter option

(* How a call's argument is handled, given its hold and the callee's
   parameter; or why the rules refuse it. An argument written `own` is
   handed [into] where the call takes it. *)
val argument_handling :
  tree:Ast.expression ->
  hold:Kava_types.hold ->
  parameter:parameter option ->
  is_log:bool ->
  into:Ownership_facts.into ->
  (Ownership_names.handling, string) result

(* A variable and the containers it is an item of, nearest first, each with
   its name: itself, then a loop's or a callback's item's array, and so on. *)
val item_chain : Binding.t -> Ownership_paths.flow -> (Binding.t * string) list

(* An item and the container it is lent by, named for a message. *)
type shared_root = { item : string; container : string }

(* A2: whether [code], another argument of a call that lends [lent] for
   change or hands it over, names an item of it, or the container it is an
   item of ([lent_chain] is [item_chain lent]); the same variable named
   again is is_lent_twice's. *)
val root_shared : Ast.expression -> lent:Binding.t -> lent_chain:(Binding.t * string) list -> Ownership_paths.flow -> shared_root option

(* Variables by their binding ids. *)
module Id_set : Set.S with type elt = int

(* The ids an expression names, as [names_variable] reads it. *)
val ids_named : Ast.expression -> Id_set.t

(* The ids a spine node (Ownership_holds.spine_child's parent) names, from
   its child's, forced only when the node goes into its child: a spine's
   ids are found foot first, each node's once, so a chain of calls never
   reads the chain again at each call. *)
val spine_node_ids : Ast.expression -> child_ids:(unit -> Id_set.t) -> Id_set.t

(* A spine call's callee's ids, from its spine child's. *)
val callee_ids : Ast.expression -> child_ids:(unit -> Id_set.t) -> Id_set.t

(* The variables a call's callee ([callee_ids]) and each of its arguments
   name, the arguments read once per call, for [is_lent_twice]. *)
type call_names

val call_names : callee_ids:Id_set.t -> arguments:Ast.element list -> call_names

(* Whether a call names the variable of its `inout` argument numbered
   [number] anywhere else: in another argument, or in its callee. *)
val is_lent_twice : call_names -> number:int -> Binding.t -> bool
