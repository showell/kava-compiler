type conversion =
  | Concatenated
  | Arithmetic
  | Signed
  | Argument of Builtin_table.argument_rule
  | Slot
  | Compared
  | Key
  | Joined

type evidence = Shaped of Kava_types.shape | Literal | A_function | Unproved

type operand = { evidence : evidence; text : unit -> string }

val check_operands : conversion -> operand list -> (unit, string) result

type spelling = Spelled of string | Unspelled

val receiver_spelled : Ast.expression -> spelling

type call_given = { argument_count : int; has_spread : bool; receiver : spelling }

val parameters : Builtin_table.builtin -> int -> (Builtin_table.argument_rule list, string) result

val arity_fault : Builtin_table.builtin -> call_given -> (unit, string) result

val method_arity_fault : string -> call_given -> (unit, string) result

val locale_compare_why : string
