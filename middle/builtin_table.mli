(* Every builtin kava knows, one row each, the one home of "what a builtin
   is". Roc oracles: KavaCost's cost table (`builtins`, `math_members`,
   `is_costed_method`; kava/roc/KavaCost.roc:92-394) and KavaCoercions'
   `signature` (kava/roc/KavaCoercions.roc:114-184), whose three tables the
   Roc keeps apart; each layer adds the columns it reads, and the rows stay
   one. The rows keep the cost table's order, since refusal text lists them
   in it (KavaRules.math_held's list of `Math`'s members). Lookups are
   hashed, built once. *)

(* A class a builtin method belongs to (KavaCost.BuiltinClass). *)
type owner = Array | String | Map | Set | Math | Object

(* How a builtin's cost is measured at the call (KavaCost.Measure). *)
type measure = Receiver_length | Receiver_and_argument_lengths | Receiver_and_argument_count | Receiver_sorted | Result_length | One

(* A built-in's parameter: what an argument there may be. [Passed] is an
   item, a value stored or a callback (KavaCoercions.ArgumentRule). *)
type argument_rule = Index | Text | Number | Scalar | Convertible | Passed

(* A built-in typed code calls, by its owner and name
   (KavaCoercions.BuiltinCall). *)
type builtin = Of_array of string | Of_text of string | Of_global of string | Of_math of string | Of_object of string

(* The cost table's rows for [owner]'s [method_name]: its measure, if the
   cost table names it. *)
val cost_measure : owner -> string -> measure option

(* Whether the cost table names a method, of any owner. *)
val is_costed_method : string -> bool

(* The names of `Math`'s members the cost table holds, in its order: the
   allow-list of `Math`'s members (`pow` is none). *)
val math_members : string list

(* Whether a global's members are builtins: an owner's name (`Math`,
   `Array`, ...), a global function's (`String`, `parseInt`, ...), or
   `console`. *)
val is_builtin_global : string -> bool

(* The names of the global `Object`'s members the table holds, in its
   order: the allow-list of `Object`'s members (`assign` is none). *)
val object_members : string list

(* A built-in's parameters in order, a call passing exactly these; None for
   one the table doesn't name, and for a constant. Every member of `Math`
   not named otherwise takes one number. *)
val signature : builtin -> argument_rule list option

(* How many of a built-in's last parameters a call may leave out, which
   the host defaults: 1 for the canvas's `stroke` and `text`, else 0. *)
val optional_count : builtin -> int

(* The type of what a built-in answers, where its row says: the canvas
   host's readings, `mouseX` and `mouseY` (numbers) and `keyIsDown` (a
   boolean). *)
val answer : builtin -> Kava_types.shape option

(* Whether a global is one of the canvas host's functions, whose rows hold
   typed code alone (the arity rule and the builtins rule pass untyped
   code's calls by). *)
val is_canvas_host : builtin -> bool

(* The canvas host functions the table types, in its order. *)
val canvas_host_names : string list

(* Whether a builtin is a constant, read and never called: `Math.PI` and
   `Math.E`. *)
val is_constant : builtin -> bool
