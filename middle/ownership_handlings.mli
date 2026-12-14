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
type parameter = { callee : string; name : string; hold : Kava_types.hold }

(* The callee's parameter numbered [number], when the program declares the
   callee. *)
val parameter : callee:Ast.expression -> number:int -> Ownership_paths.flow -> parameter option

(* How a call's argument is handled, given its hold and the callee's
   parameter; or why the rules refuse it. *)
val argument_handling :
  tree:Ast.expression -> hold:Kava_types.hold -> parameter:parameter option -> is_log:bool -> (Ownership_names.handling, string) result

(* The variables a call's callee and each of its arguments name, read once
   per call, for [is_lent_twice]. *)
type call_names

val call_names : callee:Ast.expression -> arguments:Ast.element list -> call_names

(* Whether a call names the variable of its `inout` argument numbered
   [number] anywhere else: in another argument, or in its callee. *)
val is_lent_twice : call_names -> number:int -> Binding.t -> bool
