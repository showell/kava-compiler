type operation =
  | Quotient of { floored : bool; overflow : string }
  | Remainder

type plan = { zero_tested : bool; overflow_tested : bool; i64_guarded : bool }

let planned (integer_type : Kava_integers.integer_type) operation ~(divisor : Range_facts.range option) ~(constant_divisor : bool) : plan =
  let is_quotient : bool = match operation with Quotient _ -> true | Remainder -> false in
  let tests = Trap_census.range_division_tests integer_type ~is_quotient divisor in
  let is_one_value : bool = match divisor with Some r -> r.low = r.high | None -> false in
  let i64_guarded : bool = integer_type = I64 && not (is_one_value || constant_divisor) in
  { zero_tested = tests.zero_tested; overflow_tested = tests.overflow_tested; i64_guarded }

type writer = {
  code : Code.t;
  temporary : Value_type.t -> int;
  trapped_when : string -> unit;
}

let add w instruction = Code.add w.code instruction
let numeric w op = add w (Wasm_instr.Numeric op)
let local_get w n = add w (Wasm_instr.Local_get (Local_index.of_int n))
let local_set w n = add w (Wasm_instr.Local_set (Local_index.of_int n))
let local_tee w n = add w (Wasm_instr.Local_tee (Local_index.of_int n))
let i32_const w n = add w (Wasm_instr.I32_const (Wasm_i32.of_int32 n))

let narrow w operation ~a ~b =
  (match operation with
   | Remainder | Quotient { floored = false; _ } ->
       local_get w a; numeric w Numeric_op.I32_wrap_i64;
       local_get w b; numeric w Numeric_op.I32_wrap_i64;
       numeric w (if operation = Remainder then Numeric_op.I32_rem_s else Numeric_op.I32_div_s)
   | Quotient { floored = true; _ } ->
       let a32 = w.temporary Value_type.I32 and b32 = w.temporary Value_type.I32 and r = w.temporary Value_type.I32 in
       local_get w a; numeric w Numeric_op.I32_wrap_i64; local_tee w a32;
       local_get w b; numeric w Numeric_op.I32_wrap_i64; local_tee w b32;
       numeric w Numeric_op.I32_div_s;
       local_get w a32; local_get w b32; numeric w Numeric_op.I32_rem_s;
       local_tee w r;
       i32_const w 0l; numeric w Numeric_op.I32_ne;
       local_get w r; local_get w b32; numeric w Numeric_op.I32_xor;
       i32_const w 0l; numeric w Numeric_op.I32_lt_s;
       numeric w Numeric_op.I32_and;
       numeric w Numeric_op.I32_sub);
  numeric w Numeric_op.I64_extend_i32_s

let wide w operation ~a ~b =
  local_get w a; local_get w b;
  match operation with
  | Remainder -> numeric w Numeric_op.I64_rem_s
  | Quotient { floored = false; _ } -> numeric w Numeric_op.I64_div_s
  | Quotient { floored = true; _ } ->
      numeric w Numeric_op.I64_div_s;
      let r = w.temporary Value_type.I64 in
      local_get w a; local_get w b; numeric w Numeric_op.I64_rem_s;
      local_tee w r;
      add w (Wasm_instr.I64_const 0L); numeric w Numeric_op.I64_ne;
      local_get w r; local_get w b; numeric w Numeric_op.I64_xor;
      add w (Wasm_instr.I64_const 0L); numeric w Numeric_op.I64_lt_s;
      numeric w Numeric_op.I32_and;
      numeric w Numeric_op.I64_extend_i32_u;
      numeric w Numeric_op.I64_sub

let divided w operation (integer_type : Kava_integers.integer_type) (plan : plan) ~zero =
  let b = w.temporary Value_type.I64 and a = w.temporary Value_type.I64 in
  local_set w b;
  local_set w a;
  if plan.zero_tested then begin
    local_get w b;
    numeric w Numeric_op.I64_eqz;
    w.trapped_when zero
  end;
  match integer_type with
  | I32 ->
      (match operation with
       | Quotient { overflow; _ } when plan.overflow_tested ->
           local_get w a; add w (Wasm_instr.I64_const (-2147483648L)); numeric w Numeric_op.I64_eq;
           local_get w b; add w (Wasm_instr.I64_const (-1L)); numeric w Numeric_op.I64_eq;
           numeric w Numeric_op.I32_and;
           w.trapped_when overflow
       | Quotient _ | Remainder -> ());
      narrow w operation ~a ~b
  | I64 when plan.i64_guarded ->
      local_get w a; add w (Wasm_instr.I64_const 0x4000_0000L); numeric w Numeric_op.I64_add;
      local_get w b; add w (Wasm_instr.I64_const 0x4000_0000L); numeric w Numeric_op.I64_add;
      numeric w Numeric_op.I64_or;
      add w (Wasm_instr.I64_const 0x8000_0000L);
      numeric w Numeric_op.I64_lt_u;
      let label = Code.if_ w.code (Block_type.Value Value_type.I64) in
      narrow w operation ~a ~b;
      Code.else_ w.code label;
      wide w operation ~a ~b;
      Code.end_ w.code label
  | I64 -> wide w operation ~a ~b
