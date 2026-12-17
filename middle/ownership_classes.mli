(* What the ownership rules know of a program's classes, for A1's
   allow-list (docs/ITEM_LOANS.md, A1's rule 4, and rule 7's own methods):
   the classes the program declares at its top level (the desugaring's
   class table), each one's declared fields (the reader's), its methods and
   its constructor (the tree's functions by number). *)

type t

(* The program's classes; [is_owned_result] says whether a function's
   result is written `): own T` (Ownership_facts.result_at);
   [is_changing_builtin] is Ownership_holds.is_changing_method, the one
   home of the builtins' changing methods. *)
val of_program :
  Resolve.resolved_program -> Reader_facts.t -> is_owned_result:(Lexer.source_position -> bool) -> is_changing_builtin:(string -> bool) -> t

(* A program with no class. *)
val none : t

(* Whether the program declares a class of the name. *)
val is_class : t -> string -> bool

(* Whether `new C(...)` is a new value (rule 4): every declared field of
   the class and its parents is a scalar, or none of them has an instance
   method, each constructor does nothing and no field of a type that can
   change is given a value where it is declared; a class whose parent the
   program doesn't declare is never new. *)
val makes_new : t -> string -> bool

(* Whether a class or an object literal of the program writes a method of
   the name, so a call by the name alone may be the program's, not a
   builtin's. *)
val is_program_method : t -> string -> bool

(* Whether an instance method of the name, in a class of the program,
   stores into `this` or calls a builtin's changing method on it (A4 and
   B's freeze count a call of one as a change of its receiver). *)
val is_changing_method : t -> string -> bool

(* Whether every instance method of the name the program's classes write
   is declared `): own T`, and no object literal writes one of the name. A builtin's method of the same name is the
   caller's to rule out (Ownership_fresh). *)
val is_owned_method : t -> string -> bool
