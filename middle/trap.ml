(* The middle's one trap type. Roc oracle: KavaTypingProved.Trap. *)

type position = Lexer.source_position

type compound_operator = Add_assign | Subtract_assign | Multiply_assign | Remainder_assign

type integer_operation =
  | Overflow
  | Remainder
  | Negated
  | Compound of compound_operator
  | Stepped of Ast.step * Ast.fixity
  | Divided
  | Floored
  | Converted
  | Wrapped
  | Absolute
  | Powered

type item_operation = Indexed | Stored | Missing

type kept_type = Kept_integer of Kava_integers.integer_type | Kept_number

type operation = Integer_trap of integer_operation * Kava_integers.integer_type | Kept of kept_type | Item_trap of item_operation | Made_length

type anchor = { span : Edits.span; operator : position }

type t = { position : position; operation : operation; anchor : anchor }

let is_same_trap one other : bool = one.position.offset = other.position.offset && one.operation = other.operation

let compound_assignment : Ast.binary_operator -> compound_operator option = function
  | Add -> Some Add_assign
  | Subtract -> Some Subtract_assign
  | Multiply -> Some Multiply_assign
  | Remainder -> Some Remainder_assign
  | Divide | Power | Strict_equal | Strict_not_equal | Less | Less_or_equal | Greater | Greater_or_equal | Bit_and | Bit_or | Bit_exclusive_or | Shift_left
  | Shift_right | Shift_right_unsigned ->
    None
