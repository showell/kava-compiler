(* The JavaScript a checked build adds to a function: the checks at its
   entry and at each way out, the guards a call from untyped code goes
   through, a hand-over's poison, and the functions every checked build
   carries. Roc oracle: KavaChecks (kava/roc/KavaChecks.roc).

   Every check is written on one line, beside the code it guards, so a
   checked build keeps the program's lines; each failure's message names
   the clause, the file and the line it was written on. *)

(* A clause as written ([text], on one line) and as the check runs it
   ([code]: an `ensures`' `old(x)` read from the local saved at entry). *)
type clause = { text : string; code : string; line : int }

(* A type as read, and as written. *)
type typed = { shape : Kava_types.shape; written : string }

type parameter_name = Named of string | Patterned
type parameter_type = Typed of typed | Untyped

(* A parameter: its name, or a pattern, which no check names; its type; how
   it is held; whether it is a rest (`...xs`); its line; and its name's
   token (its pattern's first). *)
type parameter = { name : parameter_name; shape : parameter_type; hold : Kava_types.hold; rest : bool; line : int; index : Tokens.index }

(* A function's result: typed (with the line its type is written on), void,
   or untyped. *)
type result_type = Typed_result of { typed : typed; line : int } | Void | Untyped_result

(* The local an `old(x)` reads, and the code that saves it at entry. *)
type old = { local : string; code : string }

type contract = { parameters : parameter list; result : result_type; required : clause list; ensured : clause list; invariants : clause list; olds : old list }

(* What failed, in which file, at which line. *)
type failure = { file : string; what : string; line : int }

(* A typed parameter's guard on a call from untyped code: the parameter's
   place in the list (counted from 0), its type, whether it is the rest
   parameter, what its failure says, and the line. The test's text is
   [edge_guard_test]'s, spelled when it is printed: a type's check is as wide
   as the type, so spelled at each function a wide record's uses cost its
   width each, a quadratic of the reader's (q174). *)
type edge_guard = { argument_index : int; shape : Kava_types.shape; rest : bool; what : string; line : int }

(* A text as a JavaScript string literal in double quotes: a double quote,
   a backslash and a line break escaped, every other byte as it is. *)
val string_literal : string -> string

(* The statement that fails with the failure's message unless [test] holds. *)
val guard : string -> failure -> string

(* A checked build's hand-over of [name] at [line]: its value, with a poison
   left in the variable that throws at any use, naming the hand-over. *)
val handed_over : file:string -> name:string -> line:int -> string

(* The checks at a function's entry, on one line, or "" for none. *)
val entry_checks : string -> contract -> string

(* The checks at each of a function's ways out, `result` its value, on one
   line, or "" for none. *)
val exit_checks : string -> contract -> string

(* The guards a call from untyped code writes for each typed parameter,
   each testing its argument in `$kava_a`. *)
val edge_guards : contract -> edge_guard list

(* The test of [guard]'s argument in `$kava_a`. *)
val edge_guard_test : edge_guard -> string

(* The functions a checked build calls, declared after the program. *)
val helpers : string

(* kava's `take`, a method under a Symbol of kava's own (ends in a line break). *)
val take_method : string

(* Test mode's functions (ends in a line break), and its call after the
   program's top level. *)
val expect_helpers : string
val expects_reported : string
