(* The ownership rules on a name: the variable it stands for, and a use of
   it, a new value given it, or its declaration, each judged by how the
   variable is held; and the refusal every part of the rules makes. Roc
   oracle: KavaOwnershipNames (kava/roc/KavaOwnershipNames.roc). *)

(* What the value a name stands for is to the code around it: kept (shared),
   lent (read in place), moved (handed over by the code), handed (written
   `own`), lent for change (`inout`), or tested. A move and a hand-over say
   where the value goes, which an owned variable's handover records. *)
type handling = Kept | Lent | Moved of Ownership_facts.into | Handed of Ownership_facts.into | Lent_for_change | Test

(* A refusal by the ownership rules, at a place: raised inside the walk and
   caught at its one boundary, Ownership.found. *)
exception Refused of Refusal.t

(* Raises [Refused] with [why] at [at]. *)
val refuse : Lexer.source_position -> string -> 'a

(* A local slot's variable: its binding (F7); a global or undeclared name
   has none. *)
val variable : Ast.slot -> Binding.t option

(* How the argument whose text starts at [at] was written. *)
val argument_hold : Ownership_paths.walk -> Lexer.source_position -> Kava_types.hold

(* Why a variable of this status can't be used here, naming it; None when it
   is live. *)
val spent_why : string -> Ownership_paths.status -> string option

(* A name read in its handling: the flow after, or a refusal. *)
val name_used : name:string -> slot:Ast.slot -> at:Lexer.source_position -> handling:handling -> Ownership_paths.flow -> Ownership_paths.flow

(* Why a use that would keep a loop's or a callback's item is refused. *)
val item_kept : string -> string -> string

(* A name given a new value: refused for an owned `const` and an `inout`
   parameter, else live again. *)
val name_assigned : name:string -> slot:Ast.slot -> at:Lexer.source_position -> Ownership_paths.flow -> Ownership_paths.flow

(* The flow with the name's variable tracked from here, live. *)
val declared :
  name:string -> slot:Ast.slot -> mode:Ownership_paths.mode -> shape:Kava_types.shape option -> Ownership_paths.flow -> Ownership_paths.flow

(* The owned variable an assignment's name stands for, when it is one of
   the walk's own function. *)
val owned_variable : Ast.slot -> Ownership_paths.flow -> Binding.t option

(* The flow with an owned append gathered, once. *)
val with_append : Ownership_paths.flow -> Ownership_facts.append -> Ownership_paths.flow
