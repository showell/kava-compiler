open Trap_census

type traps = { census : Trap_census.census; outcomes : Trap_outcomes.t }

type emitter = {
  code : Code.t;
  temporary : Value_type.t -> int;
  text_address : string -> int;
  trap_index : unit -> int;
}

let add e instruction = Code.add e.code instruction
let numeric e op = add e (Wasm_instr.Numeric op)
let i32_const e n = add e (Wasm_instr.I32_const (Wasm_i32.of_int32 (Int32.of_int n)))
let local_get e n = add e (Wasm_instr.Local_get (Local_index.of_int n))
let local_set e n = add e (Wasm_instr.Local_set (Local_index.of_int n))
let local_tee e n = add e (Wasm_instr.Local_tee (Local_index.of_int n))

let trap_called e ~before ~value ~after =
  i32_const e (e.text_address before);
  i32_const e (String.length before);
  (match value with Some local -> local_get e local | None -> add e (Wasm_instr.F64_const 0.0));
  i32_const e (match value with Some _ -> 1 | None -> 0);
  i32_const e (if after = "" then 0 else e.text_address after);
  i32_const e (String.length after);
  add e (Wasm_instr.Call (Func_index.of_int (e.trap_index ())));
  add e Wasm_instr.Unreachable

let trapped_when e message =
  let label = Code.if_ e.code Block_type.Empty in
  trap_called e ~before:message ~value:None ~after:"";
  Code.end_ e.code label

let division_writer e : Narrow_division.writer = { code = e.code; temporary = e.temporary; trapped_when = trapped_when e }

let bounds (integer_type : Kava_integers.integer_type) =
  let range = Kava_integers.range integer_type in
  (Int64.of_float range.low, Int64.of_float range.high)

let overflow_text traps trap =
  match traps.census.messages trap with
  | Trap_texts.Overflow_message text -> text
  | _ -> failwith "lowering bug: an overflow trap with no overflow message"

let range_checked_with e message integer_type =
  let low, high = bounds integer_type in
  let x = e.temporary Value_type.I64 in
  local_tee e x;
  add e (Wasm_instr.I64_const (Int64.neg low));
  numeric e Numeric_op.I64_add;
  add e (Wasm_instr.I64_const (Int64.sub high low));
  numeric e Numeric_op.I64_gt_u;
  trapped_when e message;
  local_get e x

let range_checked e traps trap integer_type = range_checked_with e (overflow_text traps trap) integer_type

let division traps (trap : Trap.t) =
  match trap.operation, traps.census.messages trap with
  | Integer_trap ((Remainder | Compound Remainder_assign), _), Trap_texts.Remainder_messages { zero } -> (Narrow_division.Remainder, zero)
  | Integer_trap (((Divided | Floored) as operation), _), Trap_texts.Division_messages { overflow; zero } ->
      (Narrow_division.Quotient { floored = (operation = Floored); overflow }, zero)
  | _ -> failwith "lowering bug: a division trap with no division messages"

let division_plan traps (trap : Trap.t) ~constant_divisor =
  let operation, _ = division traps trap in
  Narrow_division.planned (Trap.integer_type trap) operation ~divisor:(Range_facts.divisor_range traps.census.ranges trap) ~constant_divisor

let division_instructions e traps (trap : Trap.t) ~constant_divisor =
  let operation, zero = division traps trap in
  Narrow_division.divided (division_writer e) operation (Trap.integer_type trap) (division_plan traps trap ~constant_divisor) ~zero

let binary_checked ~constant_divisor e traps (trap : Trap.t) (operator : Operators.binary_operator) =
  Trap_outcomes.recorded traps.outcomes trap Checked;
  let integer_type = Trap.integer_type trap in
  match operator, integer_type with
  | (Add | Subtract), _ ->
      numeric e (if operator = Add then Numeric_op.I64_add else Numeric_op.I64_sub);
      range_checked e traps trap integer_type
  | Multiply, I32 -> numeric e Numeric_op.I64_mul; range_checked e traps trap integer_type
  | Multiply, I64 ->
      let b = e.temporary Value_type.I64 and a = e.temporary Value_type.I64 in
      local_set e b;
      local_set e a;
      local_get e a; numeric e Numeric_op.F64_convert_i64_s;
      local_get e b; numeric e Numeric_op.F64_convert_i64_s;
      numeric e Numeric_op.F64_mul;
      numeric e Numeric_op.F64_abs;
      add e (Wasm_instr.F64_const Kava_integers.safe_integer_range.high);
      numeric e Numeric_op.F64_gt;
      trapped_when e (overflow_text traps trap);
      local_get e a; local_get e b; numeric e Numeric_op.I64_mul
  | Remainder, _ -> division_instructions e traps trap ~constant_divisor
  | _ -> failwith "lowering bug: a checked operator with no check"

let elided ~constant_divisor e traps trap (operator : Operators.binary_operator) =
  Trap_outcomes.recorded traps.outcomes trap Elided;
  if operator = Remainder then division_instructions e traps trap ~constant_divisor
  else
  numeric e
    (match operator with
     | Add -> Numeric_op.I64_add
     | Subtract -> Numeric_op.I64_sub
     | Multiply -> Numeric_op.I64_mul
     | _ -> failwith "lowering bug: an elided check of an operator with no plain instruction")

let negated_checked e traps trap =
  Trap_outcomes.recorded traps.outcomes trap Checked;
  let x = e.temporary Value_type.I64 in
  local_set e x;
  add e (Wasm_instr.I64_const 0L);
  local_get e x;
  numeric e Numeric_op.I64_sub;
  range_checked e traps trap (Trap.integer_type trap)

let divided_recorded e traps (trap : Trap.t) ~constant_divisor =
  Trap_outcomes.recorded traps.outcomes trap (if is_written traps.census trap None then Checked else Elided);
  division_instructions e traps trap ~constant_divisor

let wrapped_remainder e traps (trap : Trap.t) ~divisor ~counter =
  if is_written traps.census trap (Some Operators.Remainder) then begin
    Trap_outcomes.recorded traps.outcomes trap Checked;
    let _, zero = division traps trap in
    divisor ();
    numeric e Numeric_op.I64_eqz;
    trapped_when e zero
  end
  else Trap_outcomes.recorded traps.outcomes trap Elided;
  local_get e counter

let converted_checked e traps trap =
  Trap_outcomes.recorded traps.outcomes trap Checked;
  let before, after = match traps.census.messages trap with
    | Trap_texts.Conversion_message { before; after } -> (before, after)
    | _ -> failwith "lowering bug: a conversion trap with no conversion message"
  in
  let low, high = bounds (Trap.integer_type trap) in
  let x = e.temporary Value_type.F64 in
  local_tee e x;
  local_get e x;
  numeric e Numeric_op.F64_trunc;
  numeric e Numeric_op.F64_ne;
  local_get e x;
  add e (Wasm_instr.F64_const (Int64.to_float low));
  numeric e Numeric_op.F64_lt;
  numeric e Numeric_op.I32_or;
  local_get e x;
  add e (Wasm_instr.F64_const (Int64.to_float high));
  numeric e Numeric_op.F64_gt;
  numeric e Numeric_op.I32_or;
  let label = Code.if_ e.code Block_type.Empty in
  trap_called e ~before ~value:(Some x) ~after;
  Code.end_ e.code label;
  local_get e x;
  numeric e Numeric_op.I64_trunc_f64_s

let absolute_checked e traps trap =
  Trap_outcomes.recorded traps.outcomes trap Checked;
  range_checked e traps trap (Trap.integer_type trap)

let wrapped traps trap = Trap_outcomes.recorded traps.outcomes trap Kept

let item_checked e traps (trap : Trap.t) ~array ~index =
  Trap_outcomes.recorded traps.outcomes trap Checked;
  let message = match traps.census.messages trap with
    | Trap_texts.Outside_message text -> text
    | _ -> failwith "lowering bug: an item trap with no outside message"
  in
  local_get e index;
  local_get e array;
  numeric e Numeric_op.I32_wrap_i64;
  add e (Wasm_instr.Load (Memory_access.load Memory_access.I64_load ~align:3 ~offset:Memory_layout.record_length_offset));
  (match trap.operation with
   | Item_trap Indexed -> numeric e Numeric_op.I64_ge_u
   | Item_trap Stored -> numeric e Numeric_op.I64_gt_u
   | _ -> failwith "lowering bug: an item check on a trap of no item read or store");
  trapped_when e message

type guarded_read = { start : int; stop : int; cold_start : int; cold_stop : int; address_start : int; address_stop : int }

let item_read_guarded e traps (trap : Trap.t) ~guard ~array ~index ~address ~load =
  Trap_outcomes.recorded traps.outcomes trap Checked;
  let message = match traps.census.messages trap, trap.operation with
    | Trap_texts.Outside_message text, Item_trap Indexed -> text
    | _ -> failwith "lowering bug: a guarded read on a trap of no item read"
  in
  let start = Code.length e.code in
  local_get e guard;
  local_get e index;
  local_get e array;
  numeric e Numeric_op.I32_wrap_i64;
  add e (Wasm_instr.Load (Memory_access.load Memory_access.I64_load ~align:3 ~offset:Memory_layout.record_length_offset));
  numeric e Numeric_op.I64_ge_u;
  numeric e Numeric_op.I32_and;
  let cold_start = Code.length e.code in
  trapped_when e message;
  let cold_stop = Code.length e.code in
  let address_start = Code.length e.code in
  address ();
  let address_stop = Code.length e.code in
  i32_const e 0;
  local_get e guard;
  add e Wasm_instr.Select;
  add e (Wasm_instr.Load load);
  let stop = Code.length e.code in
  { start; stop; cold_start; cold_stop; address_start; address_stop }

let unit_checked e traps (trap : Trap.t) ~unit =
  Trap_outcomes.recorded traps.outcomes trap Checked;
  let message = match traps.census.messages trap, trap.operation with
    | Trap_texts.Outside_message text, Item_trap Text_read -> text
    | _ -> failwith "lowering bug: a code unit check on a trap of no string read"
  in
  local_get e unit;
  local_get e unit;
  numeric e Numeric_op.F64_ne;
  trapped_when e message;
  local_get e unit

let missing_checked e traps (trap : Trap.t) ~found =
  Trap_outcomes.recorded traps.outcomes trap Checked;
  let message = match traps.census.messages trap with
    | Trap_texts.Missing_message text -> text
    | _ -> failwith "lowering bug: a Map's get trap with no missing message"
  in
  local_get e found;
  numeric e Numeric_op.I32_eqz;
  trapped_when e message

let is_lowered (operation : Trap.operation) : bool =
  match operation with
  | Kept _ -> true
  | Integer_trap ((Overflow | Remainder | Negated | Compound _ | Stepped _ | Converted | Divided | Floored | Wrapped | Absolute), _) -> true
  | Item_trap (Indexed | Stored | Missing | Text_read) -> true
  | Integer_trap (Powered, _) | Narrowed _ -> false
