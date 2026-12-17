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

(* A hold the ownership rules proved, by its variable: an `own let` or
   `own const` local (Owned, Owned_const), or a parameter written `inout`,
   `lent` or `own` (In_out, Lent, Owned). What each proves: a Lent or In_out
   parameter's value is never kept by its function (never handed over,
   stored or captured there); an owned variable's value has that one name
   and leaves it only at its handovers. A parameter written as a pattern
   holds no variable and has no row. [owner] is the function the variable
   belongs to, None for the top level.

   Only what the program marks is here: a value with no `own`, `lent` or
   `inout` gets no hold and no handover, though most of a program's values
   are such. A backend that needs escape facts for them (W8's escapes, for
   unmarked strings and literals; the wasm design's 3.7 and Q3) derives its
   own, and reads these only for the values they cover. *)
type held_mode = Owned | Owned_const | In_out | Lent

type held = { binding : Binding.t; name : string; mode : held_mode; owner : Ast.function_number option }

(* Where a handed-over value goes: returned or thrown out of its function;
   bound to a name a declaration or an assignment gives it; into a
   destructuring pattern's names; stored into a value (an array literal's
   item, an object literal's field, an assignment to a field or an item, a
   method's `own` argument such as `xs.push(own v)`, a class's methods); a
   call's `own` argument; handed to console.log (`console.log(own s)`),
   which keeps nothing, so the value is spent and nothing holds it after
   the call; or captured by a closure written here.

   When each option is None, so a reader treats it as unknown:
   - [Bound None]: the name has no variable of the program's (its slot is
     Global, Undeclared or Unresolved, Ownership_names.variable), so where
     the value went is not a binding the program holds;
   - [Own_argument { callee = None; _ }]: the callee is no name with a
     variable (a computed callee such as `fs[0](own s)`, or a global's
     name), so which function took the value is unknown. A method's `own`
     argument is Stored, never this. A [Some] callee names a variable,
     which may hold a function the program declares or any other function
     value. *)
type into =
  | Returned
  | Thrown
  | Bound of Binding.t option
  | Unpacked
  | Stored
  | Own_argument of { callee : Binding.t option; number : int }
  | Printed
  | Captured

(* An owned variable handed over: the variable, its name, where (the name's
   use, or the closure's `function` for a capture), and where it goes. *)
type handover = { binding : Binding.t; name : string; at : Lexer.source_position; into : into }

(* Where each owned variable was handed over by a hand-over the reader
   didn't write, each owned append, and each `take`, in the walk's order;
   and the holds proved and the owned variables' handovers, each once, in
   the order first met. *)
(* [loans]: the byte offset of each item read (its `[`) inside an item
   loan the rules accepted, `f(lent xs[k])` (ITEM_LOANS.md, B), which the
   type rules read as lent, not shared; [bare_items]: each item read passed
   bare to a `lent` parameter, whose refusal there says to lend it. Neither
   is printed by `kava-found 1`. *)
type found = {
  moves : Lexer.source_position list;
  appends : append list;
  takes : take list;
  held : held list;
  handovers : handover list;
  loans : int list;
  bare_items : int list;
}

(* A parameter's hold. The name of a parameter written as a pattern is ""
   (the Roc's ParameterHold names it so). *)
type parameter_hold = { name : string; hold : Kava_types.hold }

(* A name `own let` or `own const` declares: whether it is a `const`, and its
   declared type, if any. *)
type owned = { is_fixed : bool; shape : Kava_types.shape option }

(* A function's parameters' holds, and their declared types, each list in
   the parameters' order (the types empty for an untyped function). *)
type parameters = { holds : parameter_hold list; shapes : Kava_types.shape option list }

(* A function's result as written: whether it is `own` (`): own T`), and
   its declared type, if any, and that type as written. *)
type result = { is_owned : bool; shape : Kava_types.shape option; written : string option }

type facts

(* The reader's facts as tables, each offset taken once: two facts at one
   offset are two nodes sharing it, kava's fault (Invalid_argument), never
   one hiding the other. A lookup never consumes a fact. *)
val facts : Reader_facts.t -> facts

(* The result of the function written at [position]: not owned and of no
   type for one with no signature, or a Desugared one. *)
val result_at : facts -> Lexer.source_position -> result

(* The written parameters' types of the function written at [position],
   when it has a signature (a typed parameter or result), in order. *)
val signed_shapes_at : facts -> Lexer.source_position -> Kava_types.shape option list option

(* The type declared for the local or the parameter whose name starts at
   byte [offset], if one is written. *)
val declared_type_at : facts -> int -> Kava_types.shape option

(* The owned declaration whose name starts at byte [offset]. *)
val owned_at : facts -> int -> owned option

(* The parameters' holds of the function written at [position]: none for a
   Desugared one, which has no text of its own (a named function
   expression's wrapper shares its `function` with the function it wraps,
   whose holds these are). *)
val parameters_at : facts -> Lexer.source_position -> parameters option

(* How the argument whose first token starts at byte [offset] is written:
   `own`, `lent`, `inout`, or Shared when it is written bare. *)
val argument_hold_at : facts -> int -> Kava_types.hold

(* The offsets of every function's parameters' holds, in the reader's order. *)
val parameter_offsets : facts -> int list

(* A parameter's name as the Roc spells it: a pattern's is "". *)
val parameter_name_text : Check_texts.parameter_name -> string

(* Whether a type is a scalar to the ownership words: a number, an i32 or
   an i64, a boolean, a bigint, or a union (a record of scalars, copied).
   Each is copied, so `lent`, `inout` and `own` on one are refused
   (Typing_hold_words, ITEM_LOANS.md part C). A string is not one: it
   keeps `lent` and `own`. The one list. *)
val is_scalar : Kava_types.shape option -> bool

(* Whether no call can change a value of this type in place: a scalar
   ([is_scalar]) or a string (Steve, 12-17: "yes, refuse inout on
   strings"). `inout` on one is refused (Typing_hold_words, at a parameter
   and at an argument), and an `inout` one given a new value is left to
   that refusal (Ownership_names). The one rule for `inout`. *)
val is_unchanging : Kava_types.shape option -> bool
