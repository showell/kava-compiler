type position = Source_position.t

type compound_operator = Add_assign | Subtract_assign | Multiply_assign | Remainder_assign

type integer_operation =
  | Overflow
  | Remainder
  | Negated
  | Compound of compound_operator
  | Stepped of Operators.step
  | Divided
  | Floored
  | Converted
  | Wrapped
  | Absolute
  | Powered

type item_operation = Indexed | Stored | Missing | Text_read

type kept_type = Kept_integer of Kava_integers.integer_type | Kept_number

type operation =
  | Integer_trap of integer_operation * Kava_integers.integer_type
  | Kept of kept_type
  | Item_trap of item_operation
  | Narrowed of Kava_types.shape

type anchor = { span : Edits.span; operator : position }

type t = { position : position; operation : operation; anchor : anchor }

let compound_assignment : Operators.binary_operator -> compound_operator option = function
  | Add -> Some Add_assign
  | Subtract -> Some Subtract_assign
  | Multiply -> Some Multiply_assign
  | Remainder -> Some Remainder_assign
  | Divide | Power | Strict_equal | Strict_not_equal | Less | Less_or_equal | Greater | Greater_or_equal | Bit_and | Bit_or | Bit_exclusive_or | Shift_left
  | Shift_right | Shift_right_unsigned ->
    None

let integer_type (trap : t) : Kava_integers.integer_type =
  match trap.operation with
  | Integer_trap (_, integer_type) -> integer_type
  | _ -> failwith "lowering bug: an integer check on a trap of no integer type"
