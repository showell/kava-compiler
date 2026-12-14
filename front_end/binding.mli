(* A local declaration's identity (binding.ml; docs/MIDDLE_TYPES.md, F7):
   the one home of a binding id. Resolve mints them, one scope at a time:
   each scope Resolve enters gets a base, and the name at index i of that
   scope's names is [nth base i]. Ids are unique per program and below its
   Resolve.resolved_program.binding_count, with gaps where a scope lists a
   name twice (the repeat's index is never a binding). A binding id names a
   declaration inside the middle and is never the key of a fact the middle
   gives a backend (C1). *)
type t = private int

(* The base of a scope the parser built and Resolve has not entered: every
   scope-opening node's base until Resolve, and after it a block's, a
   switch's or a catch clause's that opens no scope. [nth] refuses it. *)
val unminted : t

(* The first scope's base. *)
val first : t

(* The binding [index] names past [base]: a declaration's, a slot's, and
   the next scope's base past a scope's names; invalid_arg on [unminted]
   or a negative index. Resolve's and the walks' only arithmetic on
   bindings. *)
val nth : t -> int -> t

val compare : t -> t -> int

(* For arrays indexed by binding; nothing else. *)
val to_int : t -> int
