(* The implicit conversions typed code may make, JavaScript's coercions
   held to an allow-list, and the one arity of each builtin. Roc oracle:
   KavaCoercions (kava/roc/KavaCoercions.roc). Each refusal's text is
   kava's, byte for byte; an operand's text is made only for a refusal. *)

(* A site where JavaScript converts a value by itself. *)
type conversion =
  | Concatenated  (* a `+` with a string on either side: each side *)
  | Arithmetic  (* `+` with no string side, `-`, `*`, `/`, `%`, `**`: the two sides *)
  | Signed  (* a unary `+` or `-`: its operand *)
  | Argument of Builtin_table.argument_rule  (* a built-in's argument *)
  | Slot  (* a template's `${...}` *)
  | Compared  (* `<`, `<=`, `>`, `>=`: the two sides *)
  | Key  (* `o[k]`: the key *)
  | Joined  (* `xs.join(...)`: the receiver's item *)

(* The evidence of what a value is: the type the rules proved of it, a whole
   number written bare, a function, or nothing. *)
type evidence = Shaped of Kava_types.shape | Literal | A_function | Unproved

(* An operand: its evidence, and its text, made only for a refusal. *)
type operand = { evidence : evidence; text : unit -> string }

(* Nothing, or why the site refuses one of its operands. *)
val check_operands : conversion -> operand list -> (unit, string) result

(* A receiver as the program spells it, when that is short: a name, a
   name's property, or a short string literal with nothing to escape. *)
type spelling = Spelled of string | Unspelled

val receiver_spelled : Ast.expression -> spelling

(* A call as given: its arguments' count, whether one is a spread, and its
   receiver's spelling, for the fix to name it. *)
type call_given = { argument_count : int; has_spread : bool; receiver : spelling }

(* Each argument's parameter for a call of [argument_count] arguments, or
   why typed code may not make the call: a timer, `localeCompare`, or a
   built-in the table doesn't name. *)
val parameters : Builtin_table.builtin -> int -> (Builtin_table.argument_rule list, string) result

(* Why a call of a built-in the table names doesn't pass exactly its
   parameters (`arity: ...`), or nothing; a built-in it doesn't name is
   never held. *)
val arity_fault : Builtin_table.builtin -> call_given -> (unit, string) result

(* [arity_fault] for a method of a receiver of no proved type, by its name:
   the array's arity, or the string's, or the one both share; a name whose
   two arities differ is not held. *)
val method_arity_fault : string -> call_given -> (unit, string) result

(* Why typed code may not call `localeCompare`: no backend has the collation. *)
val locale_compare_why : string
