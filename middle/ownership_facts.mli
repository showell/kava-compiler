(* The ownership rules' input and output: the reader's facts about holds,
   as tables keyed by byte offset, built once per program; and what the
   rules found in a program they let be. Roc oracle: KavaOwnership.Found,
   KavaOwnershipTypes.Facts and KavaOwnership.found_in's building of the
   facts (kava/roc/KavaOwnership.roc, KavaOwnershipTypes.roc). *)

(* An owned append: the name appended to, and where its `+` stands as the
   compiled code places it. For `s += e` the two are the target's one place;
   for `s = s + e`, the right side's `s` and the `+`, never equal, which is
   how the printer tells the two forms apart (the Roc's `form`). *)
type append = { name : Lexer.source_position; operator : Lexer.source_position }

(* A `take`: the `.` or `?.` before it, which checked and strip modes write
   as kava's method, and its call's place, which the bytecode carries. *)
type take = { dot : Lexer.source_position; call : Lexer.source_position }

(* Where each owned variable was handed over by a hand-over the reader
   didn't write, each owned append, and each `take`, in the walk's order. *)
type found = { moves : Lexer.source_position list; appends : append list; takes : take list }

(* A parameter's hold. The name of a parameter written as a pattern is ""
   (the Roc's ParameterHold names it so). *)
type parameter_hold = { name : string; hold : Kava_types.hold }

(* A typed function's parameter's declared type, by its name ("" for a
   pattern). *)
type parameter_typing = { name : string; shape : Kava_types.shape option }

(* A name `own let` or `own const` declares: whether it is a `const`, and its
   declared type, if any. *)
type owned = { is_fixed : bool; shape : Kava_types.shape option }

(* A function's parameters' holds, and their declared types. *)
type parameters = { holds : parameter_hold list; shapes : parameter_typing list }

type facts

(* The reader's facts as tables. A table keeps the first fact at an offset,
   as the Roc's find_first does, and a lookup never consumes one. *)
val facts : Reader_facts.t -> facts

(* The owned declaration whose name starts at byte [offset]. *)
val owned_at : facts -> int -> owned option

(* The parameters' holds of the function that starts at byte [offset]. *)
val parameters_at : facts -> int -> parameters option

(* How the argument whose first token starts at byte [offset] is written:
   `own`, `lent`, `inout`, or Shared when it is written bare. *)
val argument_hold_at : facts -> int -> Kava_types.hold

(* The offsets of every function's parameters' holds, in the reader's order. *)
val parameter_offsets : facts -> int list

(* A parameter's name as the Roc spells it: a pattern's is "". *)
val parameter_name_text : Check_texts.parameter_name -> string
