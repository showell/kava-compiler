(* The middle's one trap type. Roc oracle: KavaTypingProved.Trap. *)

type position = Lexer.source_position

type integer_operation =
  | Overflow
  | Remainder
  | Negated
  | Compound of Ast.binary_operator
  | Stepped of Ast.step * Ast.fixity
  | Divided
  | Floored
  | Converted
  | Wrapped
  | Absolute
  | Powered

type item_operation = Indexed | Stored | Missing

type kept_type = Kept_integer of Kava_integers.integer_type | Kept_number

type operation = Integer_trap of integer_operation * Kava_integers.integer_type | Kept of kept_type | Item_trap of item_operation

type anchor = { span : Edits.span; operator : position }

type t = { position : position; operation : operation; anchor : anchor }

let is_same_trap one other : bool = one.position.offset = other.position.offset && one.operation = other.operation
